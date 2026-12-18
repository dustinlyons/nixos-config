{ config, lib, pkgs, user ? "dustin", ... }:

# Privileged local Conductly production DB snapshot loader (CON-1659 / ATL-280).
#
# Security boundary:
#   - `conductly-db-backups-production` holds raw unmasked disaster-recovery dumps
#     (full PII + live school gateway keys before scrubbing).
#   - Its read-only GCS service account key lives at /etc/atlas-db-snapshot/gcs-key.json
#     (0400 root:root), unreadable by `dustin` and autonomous coding agents.
#   - This root-owned systemd oneshot downloads the newest backup into a root-only
#     RuntimeDirectory (/run/atlas-db-snapshot-loader, 0700), loads it into a private
#     staging database (`conductly_snapshot_incoming`), scrubs live credentials, runs
#     Conductly's canonical `php artisan db:sanitize-snapshot --force --json` and
#     `--check-only --json` verification, exports a verified sanitized archive for
#     Jenkins rehearsals, atomically swaps the verified tables into `conductly`, and
#     deletes the raw `.sql.gz` immediately (and on any trap/error).
#
# Schedule:
#   Runs 3x/day at 05:15, 12:15, and 17:15 America/New_York (15 minutes after
#   Conductly's scheduled `db:backup` uploads), skipping cleanly if the newest GCS
#   object is already loaded.
#
# On-demand triggers (safe, zero-argument, no raw secret exposure):
#   atlas-refresh-db-snapshot          # load if GCS has a newer backup
#   atlas-refresh-db-snapshot --force  # reload latest GCS backup even if already loaded
#   atlas-refresh-db-snapshot --status # print /var/lib/atlas-db-snapshot-loader/status.json
let
  homeDir = "/home/${user}";
  conductlyRepo = "${homeDir}/src/conductly";
  gcsKeyPath = "/etc/atlas-db-snapshot/gcs-key.json";
  gcsBucket = "conductly-db-backups-production";
  gcsPrefix = "db-backups/production/";
  stateDir = "/var/lib/atlas-db-snapshot-loader";
  statusFile = "${stateDir}/status.json";
  lastObjectFile = "${stateDir}/last_object";
  stagingDb = "conductly_snapshot_incoming";
  oldDb = "conductly_snapshot_old";
  keepSanitized = 3;
  sharedSnapshotDir = "/var/lib/conductly-snapshots";
  sharedSnapshotGroup = "conductly-snapshots";

  pythonWithGcs = pkgs.python3.withPackages (ps: with ps; [
    cryptography
    requests
  ]);

  gcsFetchLatest = pkgs.writeText "atlas-db-snapshot-gcs-fetch.py" ''
    import base64
    import json
    import sys
    import time
    import urllib.parse

    import requests
    from cryptography.hazmat.primitives import hashes, serialization
    from cryptography.hazmat.primitives.asymmetric import padding

    SCOPE = "https://www.googleapis.com/auth/devstorage.read_only"


    def b64url(data: bytes) -> str:
        return base64.urlsafe_b64encode(data).rstrip(b"=").decode("ascii")


    def mint_token(creds: dict) -> str:
        now = int(time.time())
        header = {"alg": "RS256", "typ": "JWT"}
        claims = {
            "iss": creds["client_email"],
            "scope": SCOPE,
            "aud": creds.get("token_uri", "https://oauth2.googleapis.com/token"),
            "iat": now,
            "exp": now + 3600,
        }
        signing_input = f"{b64url(json.dumps(header).encode())}.{b64url(json.dumps(claims).encode())}"
        key = serialization.load_pem_private_key(creds["private_key"].encode("utf-8"), password=None)
        sig = key.sign(signing_input.encode("ascii"), padding.PKCS1v15(), hashes.SHA256())
        assertion = f"{signing_input}.{b64url(sig)}"

        resp = requests.post(
            claims["aud"],
            data={
                "grant_type": "urn:ietf:params:oauth:grant-type:jwt-bearer",
                "assertion": assertion,
            },
            timeout=20,
        )
        resp.raise_for_status()
        return resp.json()["access_token"]


    def list_backups(token: str, bucket: str, prefix: str) -> list[dict]:
        items: list[dict] = []
        page_token = None
        url = "https://storage.googleapis.com/storage/v1/b/" + urllib.parse.quote(bucket, safe="") + "/o"
        while True:
            params = {"prefix": prefix}
            if page_token:
                params["pageToken"] = page_token
            resp = requests.get(
                url,
                headers={"Authorization": f"Bearer {token}"},
                params=params,
                timeout=30,
            )
            resp.raise_for_status()
            data = resp.json()
            for item in data.get("items", []):
                name = item.get("name", "")
                if name.endswith(".sql.gz") and "/conductly-" in name:
                    items.append(item)
            page_token = data.get("nextPageToken")
            if not page_token:
                break
        return items


    def main() -> int:
        if len(sys.argv) < 5:
            sys.stderr.write("usage: fetch.py <key.json> <bucket> <prefix> <check|download> [dest]\n")
            return 2

        key_path, bucket, prefix, mode = sys.argv[1:5]
        with open(key_path, "r", encoding="utf-8") as fh:
            creds = json.load(fh)

        token = mint_token(creds)
        items = list_backups(token, bucket, prefix)
        if not items:
            sys.stderr.write(f"no backup objects found under gs://{bucket}/{prefix}\n")
            return 1

        # Sort by updated timestamp, breaking ties by object name.
        items.sort(key=lambda it: (it.get("updated", ""), it.get("name", "")), reverse=True)
        newest = items[0]
        result = {
            "bucket": bucket,
            "object": newest["name"],
            "size": int(newest.get("size", 0)),
            "updated": newest.get("updated", ""),
            "generation": str(newest.get("generation", "")),
        }

        if mode == "download":
            if len(sys.argv) < 6:
                sys.stderr.write("download mode requires destination path\n")
                return 2
            dest = sys.argv[5]
            obj_url = (
                "https://storage.googleapis.com/storage/v1/b/"
                + urllib.parse.quote(bucket, safe="")
                + "/o/"
                + urllib.parse.quote(newest["name"], safe="")
            )
            written = 0
            with requests.get(
                obj_url,
                headers={"Authorization": f"Bearer {token}"},
                params={"alt": "media"},
                stream=True,
                timeout=(20, 300),
            ) as resp:
                resp.raise_for_status()
                with open(dest, "wb") as out:
                    for chunk in resp.iter_content(chunk_size=1024 * 1024):
                        if chunk:
                            out.write(chunk)
                            written += len(chunk)
            if result["size"] > 0 and written != result["size"]:
                sys.stderr.write(
                    f"incomplete download: expected {result['size']} bytes, got {written}\n"
                )
                return 1
            result["downloaded_bytes"] = written

        print(json.dumps(result))
        return 0


    if __name__ == "__main__":
        raise SystemExit(main())
  '';

  loaderScript = pkgs.writeShellApplication {
    name = "atlas-db-snapshot-loader";
    runtimeInputs = with pkgs; [
      coreutils
      findutils
      gnugrep
      gnused
      gzip
      mariadb
      php84
      pythonWithGcs
      util-linux
    ];
    text = ''
      set -euo pipefail

      FORCE_REFRESH="''${FORCE_REFRESH:-0}"
      REPO="${conductlyRepo}"
      LOCAL_ENV="$REPO/.env"
      KEY_PATH="${gcsKeyPath}"
      BUCKET="${gcsBucket}"
      PREFIX="${gcsPrefix}"
      STATE_DIR="${stateDir}"
      STATUS_FILE="${statusFile}"
      LAST_OBJ_FILE="${lastObjectFile}"
      STAGING_DB="${stagingDb}"
      OLD_DB="${oldDb}"
      SNAPSHOT_DIR="$REPO/storage/app/db-snapshots"
      SHARED_SNAPSHOT_DIR="${sharedSnapshotDir}"
      SHARED_SNAPSHOT_GROUP="${sharedSnapshotGroup}"
      RUNTIME_DIR="''${RUNTIME_DIRECTORY:-/run/atlas-db-snapshot-loader}"
      RAW_FILE="$RUNTIME_DIR/raw-production-backup.sql.gz"
      START_EPOCH="$(date +%s)"

      mkdir -p "$STATE_DIR" "$RUNTIME_DIR"
      chmod 0755 "$STATE_DIR"
      chmod 0700 "$RUNTIME_DIR"

      exec 9>/run/atlas-db-snapshot-loader.lock
      flock -n 9 || {
        echo "Another snapshot refresh is already running; exiting." >&2
        exit 0
      }

      CURRENT_OBJECT=""
      CURRENT_UPDATED=""
      CURRENT_SIZE=0
      LOCAL_HOST="127.0.0.1"
      LOCAL_PORT="3306"
      LOCAL_DB="conductly"
      LOCAL_USER="app"
      LOCAL_PASS=""
      DB_READY=0

      write_status() {
        local ok="$1"
        local status="$2"
        local error_msg="$3"
        local tables="''${4:-0}"
        local export_path="''${5:-}"
        local now_iso duration_s
        now_iso="$(date -u +%Y-%m-%dT%H:%M:%SZ)"
        duration_s="$(( $(date +%s) - START_EPOCH ))"

        python3 -c '
import json, os, sys
(
    path, ok_s, status, err, bucket, obj, updated, size_s,
    refreshed_at, db, tables_s, export_path, dur_s
) = sys.argv[1:]
payload = {
    "ok": ok_s == "true",
    "status": status,
    "bucket": bucket,
    "object": obj or None,
    "object_updated_at": updated or None,
    "object_bytes": int(size_s) if size_s.isdigit() else 0,
    "refreshed_at": refreshed_at,
    "database": db,
    "tables": int(tables_s) if tables_s.isdigit() else 0,
    "sanitized_export": export_path or None,
    "duration_s": int(dur_s) if dur_s.isdigit() else 0,
    "error": err or None,
}
tmp = path + ".tmp"
with open(tmp, "w", encoding="utf-8") as fh:
    json.dump(payload, fh, indent=2)
    fh.write("\n")
os.chmod(tmp, 0o644)
os.replace(tmp, path)
' "$STATUS_FILE" "$ok" "$status" "$error_msg" "$BUCKET" \
          "$CURRENT_OBJECT" "$CURRENT_UPDATED" "$CURRENT_SIZE" "$now_iso" \
          "$LOCAL_DB" "$tables" "$export_path" "$duration_s"
      }

      lmysql() {
        MYSQL_PWD="$LOCAL_PASS" mariadb --skip-ssl -h "$LOCAL_HOST" -P "$LOCAL_PORT" -u "$LOCAL_USER" "$@"
      }

      cleanup() {
        rm -f "$RAW_FILE"
        rm -f "$SHARED_SNAPSHOT_DIR"/conductly-sanitized-*.tmp.$$ 2>/dev/null || true
        if [ "$DB_READY" = "1" ]; then
          lmysql -e "DROP DATABASE IF EXISTS \`$STAGING_DB\`; DROP DATABASE IF EXISTS \`$OLD_DB\`;" >/dev/null 2>&1 || true
        fi
      }
      trap cleanup EXIT

      publish_shared_snapshots() {
        install -d -m 0750 -o root -g "$SHARED_SNAPSHOT_GROUP" "$SHARED_SNAPSHOT_DIR"
        rm -f "$SHARED_SNAPSHOT_DIR"/conductly-sanitized-*.tmp.*

        local -a keep_names=()
        local src base dst tmp existing k keep
        while IFS= read -r src; do
          [ -n "$src" ] || continue
          base="$(basename "$src")"
          keep_names+=("$base")
          dst="$SHARED_SNAPSHOT_DIR/$base"
          if [ ! -f "$dst" ] || [ "$src" -nt "$dst" ] || [ "$(stat -c %s "$src")" != "$(stat -c %s "$dst")" ]; then
            tmp="$dst.tmp.$$"
            cp --preserve=timestamps -f "$src" "$tmp"
            chown "root:$SHARED_SNAPSHOT_GROUP" "$tmp"
            chmod 0640 "$tmp"
            mv -f "$tmp" "$dst"
          else
            chown "root:$SHARED_SNAPSHOT_GROUP" "$dst"
            chmod 0640 "$dst"
          fi
        done < <(
          find "$SNAPSHOT_DIR" -maxdepth 1 -type f -name 'conductly-sanitized-*.sql.gz' -printf '%T@ %p\n' 2>/dev/null \
            | sort -rn \
            | head -n "${toString keepSanitized}" \
            | cut -d' ' -f2-
        )

        while IFS= read -r existing; do
          [ -n "$existing" ] || continue
          base="$(basename "$existing")"
          keep=0
          if [ "''${#keep_names[@]}" -gt 0 ]; then
            for k in "''${keep_names[@]}"; do
              if [ "$k" = "$base" ]; then
                keep=1
                break
              fi
            done
          fi
          if [ "$keep" -eq 0 ]; then
            rm -f "$existing"
          fi
        done < <(find "$SHARED_SNAPSHOT_DIR" -maxdepth 1 -type f -name 'conductly-sanitized-*.sql.gz' 2>/dev/null)
      }

      fail() {
        local status="$1"
        local msg="$2"
        echo "ERROR [$status]: $msg" >&2
        write_status "false" "$status" "$msg" "0" ""
        exit 1
      }

      read_local_env() {
        grep -E "^$1=" "$LOCAL_ENV" | head -1 | cut -d= -f2- \
          | sed -e 's/^"//' -e 's/"$//' -e "s/^'//" -e "s/'\$//" -e 's/[[:space:]]*$//'
      }

      as_user() {
        runuser -u ${user} -- "$@"
      }

      [ -f "$KEY_PATH" ] || fail "missing_gcs_key" "Root-only GCS key not found at $KEY_PATH"
      [ -d "$REPO" ] || fail "missing_repo" "Conductly repo not found at $REPO"
      [ -f "$LOCAL_ENV" ] || fail "missing_env" "Conductly .env not found at $LOCAL_ENV"

      LOCAL_APP_ENV="$(read_local_env APP_ENV || true)"
      [ "$LOCAL_APP_ENV" = "local" ] || fail "unsafe_env" "Refusing to run: APP_ENV='$LOCAL_APP_ENV' (expected 'local')"

      LOCAL_HOST="$(read_local_env DB_HOST || true)"; LOCAL_HOST="''${LOCAL_HOST:-127.0.0.1}"
      LOCAL_PORT="$(read_local_env DB_PORT || true)"; LOCAL_PORT="''${LOCAL_PORT:-3306}"
      LOCAL_DB="$(read_local_env DB_DATABASE || true)"; LOCAL_DB="''${LOCAL_DB:-conductly}"
      LOCAL_USER="$(read_local_env DB_USERNAME || true)"; LOCAL_USER="''${LOCAL_USER:-app}"
      LOCAL_PASS="$(read_local_env DB_PASSWORD || true)"

      case "$LOCAL_DB" in
        conductly|conductly_*) ;;
        *) fail "unsafe_target_db" "Refusing to touch database '$LOCAL_DB'" ;;
      esac

      # Verify MariaDB is running locally (never over an SSH tunnel).
      DB_HOSTNAME="$(lmysql -N -e 'SELECT @@hostname' 2>/dev/null || true)"
      [ -n "$DB_HOSTNAME" ] || fail "mariadb_unavailable" "Cannot reach local MariaDB at $LOCAL_HOST:$LOCAL_PORT"
      [ "$DB_HOSTNAME" = "$(uname -n)" ] || fail "unsafe_db_host" "MariaDB reports host '$DB_HOSTNAME' != '$(uname -n)'"

      # Ensure LOCAL_USER can create/drop/rename the staging and swap databases.
      # Conductly's devenv MariaDB grants `app`@`localhost` privileges per-database,
      # so a fresh datadir lacks grants on conductly_snapshot_incoming/_old until
      # granted by local passwordless root.
      mariadb --skip-ssl -h "$LOCAL_HOST" -P "$LOCAL_PORT" -u root -e \
        "GRANT ALL PRIVILEGES ON \`$STAGING_DB\`.* TO '$LOCAL_USER'@'localhost';
         GRANT ALL PRIVILEGES ON \`$OLD_DB\`.* TO '$LOCAL_USER'@'localhost';
         FLUSH PRIVILEGES;" >/dev/null 2>&1 || true

      DB_READY=1

      PHP_BIN="${pkgs.php84}/bin/php"

      # Verify Conductly's resolved Laravel config has all outbound email/SMS disabled.
      OUTBOUND_OUT="$(as_user env -C "$REPO" -u APP_ENV "$PHP_BIN" artisan tinker --execute='
        echo "mailer=".config("mail.default")."\n";
        echo "mail_disabled=".(config("mail.disable_sending") ? "yes" : "no")."\n";
        echo "sms=".get_class(app(\App\Services\TwilioService::class))."\n";
      ' 2>/dev/null || true)"

      MAILER="$(sed -n 's/^mailer=//p' <<<"$OUTBOUND_OUT")"
      MAIL_DISABLED="$(sed -n 's/^mail_disabled=//p' <<<"$OUTBOUND_OUT")"
      SMS_CLASS="$(sed -n 's/^sms=//p' <<<"$OUTBOUND_OUT")"

      case "$MAILER" in
        log|array) ;;
        *) fail "outbound_guard_failed" "MAIL_MAILER resolves to '$MAILER' (must be log or array)" ;;
      esac
      [ "$MAIL_DISABLED" = "yes" ] || fail "outbound_guard_failed" "MAIL_DISABLE_SENDING is not enabled"
      [ "$SMS_CLASS" = 'App\Services\Sms\LogTwilioService' ] || fail "outbound_guard_failed" "TwilioService resolves to '$SMS_CLASS'"

      # 1. Check newest object in GCS before downloading.
      META_JSON="$(python3 "${gcsFetchLatest}" "$KEY_PATH" "$BUCKET" "$PREFIX" check)" \
        || fail "gcs_list_failed" "Failed to list backups in gs://$BUCKET/$PREFIX"

      CURRENT_OBJECT="$(python3 -c 'import json,sys; print(json.load(sys.stdin)["object"])' <<<"$META_JSON")"
      CURRENT_UPDATED="$(python3 -c 'import json,sys; print(json.load(sys.stdin)["updated"])' <<<"$META_JSON")"
      CURRENT_SIZE="$(python3 -c 'import json,sys; print(json.load(sys.stdin)["size"])' <<<"$META_JSON")"

      LAST_OBJECT=""
      [ -f "$LAST_OBJ_FILE" ] && LAST_OBJECT="$(cat "$LAST_OBJ_FILE" 2>/dev/null || true)"

      EXISTING_TABLES="$(lmysql -N -e "SELECT COUNT(*) FROM information_schema.tables WHERE table_schema='$LOCAL_DB' AND table_type='BASE TABLE';" 2>/dev/null || echo 0)"
      LATEST_EXPORT="$(find "$SNAPSHOT_DIR" -maxdepth 1 -type f -name 'conductly-sanitized-*.sql.gz' -printf '%T@ %p\n' 2>/dev/null | sort -rn | head -1 | cut -d' ' -f2- || true)"

      if [ "$FORCE_REFRESH" != "1" ] && [ "$CURRENT_OBJECT" = "$LAST_OBJECT" ] && [ "$EXISTING_TABLES" -ge 100 ] && [ -n "$LATEST_EXPORT" ]; then
        publish_shared_snapshots
        echo "Already up to date with $CURRENT_OBJECT ($EXISTING_TABLES tables); skipping."
        write_status "true" "skipped_no_new_dump" "" "$EXISTING_TABLES" "$LATEST_EXPORT"
        exit 0
      fi

      # 2. Download newest backup into root-only RuntimeDirectory.
      echo "Downloading gs://$BUCKET/$CURRENT_OBJECT ($CURRENT_SIZE bytes)..."
      python3 "${gcsFetchLatest}" "$KEY_PATH" "$BUCKET" "$PREFIX" download "$RAW_FILE" >/dev/null \
        || fail "gcs_download_failed" "Failed to download gs://$BUCKET/$CURRENT_OBJECT"

      gzip -t "$RAW_FILE" 2>/dev/null || fail "corrupt_gzip" "Downloaded backup failed gzip integrity check"
      gunzip -c "$RAW_FILE" | tail -c 200 | grep -q -- "-- Dump completed" \
        || fail "incomplete_dump" "Downloaded backup is missing mysqldump completion trailer"

      # 3. Load into fresh staging DB so live `conductly` never sees unsanitized rows.
      echo "Loading into staging database '$STAGING_DB'..."
      lmysql -e "DROP DATABASE IF EXISTS \`$STAGING_DB\`; CREATE DATABASE \`$STAGING_DB\` CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci;"
      # shellcheck disable=SC2016
      gunzip -c "$RAW_FILE" \
        | sed -E 's/DEFINER=`[^`]*`@`[^`]*`//g' \
        | lmysql "$STAGING_DB" \
        || fail "mysql_load_failed" "Failed loading SQL dump into $STAGING_DB"

      # Delete raw unmasked dump immediately once loaded into staging DB.
      rm -f "$RAW_FILE"

      # 4. Belt-and-suspenders SQL credential scrub before Laravel boots against staging DB.
      PRESENT="$(lmysql -N "$STAGING_DB" -e \
        "SELECT table_name FROM information_schema.tables WHERE table_schema='$STAGING_DB'
           AND table_name IN ('organizations','google_calendar_connections','gmail_connections');")"
      SCRUB_SQL=""
      if grep -qx organizations <<<"$PRESENT"; then
        SCRUB_SQL+="UPDATE organizations SET stripe_secret_key=NULL, stripe_publishable_key=NULL,
          optimize_gateway_private_key=NULL, optimize_gateway_public_key=NULL,
          optimize_webhook_signature_key=NULL;"
      fi
      if grep -qx google_calendar_connections <<<"$PRESENT"; then
        SCRUB_SQL+="UPDATE google_calendar_connections SET refresh_token=NULL, access_token=NULL,
          token_expires_at=NULL, status='paused';"
      fi
      if grep -qx gmail_connections <<<"$PRESENT"; then
        SCRUB_SQL+="UPDATE gmail_connections SET refresh_token=NULL, access_token=NULL,
          token_expires_at=NULL, status='revoked';"
      fi
      if [ -n "$SCRUB_SQL" ]; then
        lmysql "$STAGING_DB" -e "$SCRUB_SQL" || fail "credential_scrub_failed" "SQL credential scrub failed on $STAGING_DB"
      fi

      # Ensure no cached config can redirect DB_DATABASE away from STAGING_DB.
      if [ -f "$REPO/bootstrap/cache/config.php" ]; then
        as_user env -C "$REPO" "$PHP_BIN" artisan config:clear --quiet \
          || fail "config_clear_failed" "Could not clear cached Laravel config"
      fi
      [ ! -f "$REPO/bootstrap/cache/config.php" ] || fail "config_cache_present" "bootstrap/cache/config.php still exists"

      # 5. Run canonical Conductly sanitizer + leak check on staging DB.
      echo "Running canonical db:sanitize-snapshot on '$STAGING_DB'..."
      SANITIZE_JSON="$(as_user env -C "$REPO" -u APP_ENV DB_DATABASE="$STAGING_DB" "$PHP_BIN" artisan db:sanitize-snapshot --force --json)" \
        || fail "sanitize_failed" "php artisan db:sanitize-snapshot --force failed on $STAGING_DB"

      python3 -c '
import json, sys
target = sys.argv[1]
data = json.load(sys.stdin)
if not (data.get("ok") is True and not data.get("leaks_remaining") and data.get("database") == target):
    sys.stderr.write(f"sanitize check failed: {data}\n")
    sys.exit(1)
' "$STAGING_DB" <<<"$SANITIZE_JSON" \
        || fail "sanitize_verify_failed" "db:sanitize-snapshot reported leaks or wrong database"

      CHECK_JSON="$(as_user env -C "$REPO" -u APP_ENV DB_DATABASE="$STAGING_DB" "$PHP_BIN" artisan db:sanitize-snapshot --check-only --json)" \
        || fail "leak_check_failed" "php artisan db:sanitize-snapshot --check-only failed on $STAGING_DB"

      python3 -c '
import json, sys
target = sys.argv[1]
data = json.load(sys.stdin)
if not (data.get("ok") is True and not data.get("leaks_remaining") and data.get("database") == target):
    sys.stderr.write(f"check-only failed: {data}\n")
    sys.exit(1)
' "$STAGING_DB" <<<"$CHECK_JSON" \
        || fail "leak_check_verify_failed" "db:sanitize-snapshot --check-only reported remaining leaks"

      # 6. Sanity counts on sanitized staging DB.
      STAGING_TABLES="$(lmysql -N -e "SELECT COUNT(*) FROM information_schema.tables WHERE table_schema='$STAGING_DB' AND table_type='BASE TABLE';")"
      USERS_COUNT="$(lmysql -N "$STAGING_DB" -e "SELECT COUNT(*) FROM users;" 2>/dev/null || echo 0)"
      ORGS_COUNT="$(lmysql -N "$STAGING_DB" -e "SELECT COUNT(*) FROM organizations;" 2>/dev/null || echo 0)"
      HAS_MIGRATIONS="$(lmysql -N -e "SELECT COUNT(*) FROM information_schema.tables WHERE table_schema='$STAGING_DB' AND table_name='migrations';")"

      [ "$STAGING_TABLES" -ge 100 ] || fail "sanity_check_failed" "Expected >= 100 tables, got $STAGING_TABLES"
      [ "$USERS_COUNT" -gt 0 ] || fail "sanity_check_failed" "users table is empty"
      [ "$ORGS_COUNT" -gt 0 ] || fail "sanity_check_failed" "organizations table is empty"
      [ "$HAS_MIGRATIONS" -eq 1 ] || fail "sanity_check_failed" "migrations table missing"

      # 7. Export verified sanitized snapshot for Jenkins / staging rehearsals.
      as_user mkdir -p "$SNAPSHOT_DIR"
      EXPORT_FILE="$SNAPSHOT_DIR/conductly-sanitized-$(date +%Y%m%d).sql.gz"
      EXPORT_TMP="$EXPORT_FILE.tmp.$$"
      echo "Exporting verified sanitized snapshot to $EXPORT_FILE..."
      MYSQL_PWD="$LOCAL_PASS" mariadb-dump --single-transaction --quick --routines --triggers \
        --default-character-set=utf8mb4 --hex-blob \
        --skip-ssl -h "$LOCAL_HOST" -P "$LOCAL_PORT" -u "$LOCAL_USER" "$STAGING_DB" \
        | gzip -1 > "$EXPORT_TMP" \
        || { rm -f "$EXPORT_TMP"; fail "export_failed" "Failed exporting sanitized snapshot"; }
      chown ${user}:users "$EXPORT_TMP"
      chmod 0600 "$EXPORT_TMP"
      mv -f "$EXPORT_TMP" "$EXPORT_FILE"

      # Prune older sanitized exports, keeping newest ${toString keepSanitized}.
      find "$SNAPSHOT_DIR" -maxdepth 1 -type f -name 'conductly-sanitized-*.sql.gz' -printf '%T@ %p\n' 2>/dev/null \
        | sort -rn \
        | tail -n +"$(( ${toString keepSanitized} + 1 ))" \
        | cut -d' ' -f2- \
        | while IFS= read -r old_export; do [ -n "$old_export" ] && rm -f "$old_export"; done

      # Publish verified sanitized exports to the shared read-only directory for Jenkins rehearsals.
      publish_shared_snapshots

      # 8. Swap sanitized staging DB into LOCAL_DB atomically when no views/triggers/routines exist.
      lmysql -e "CREATE DATABASE IF NOT EXISTS \`$LOCAL_DB\` CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci;"
      NON_TABLE_COUNT="$(lmysql -N -e "
        SELECT
          (SELECT COUNT(*) FROM information_schema.tables WHERE table_schema IN ('$STAGING_DB','$LOCAL_DB') AND table_type='VIEW')
          + (SELECT COUNT(*) FROM information_schema.triggers WHERE trigger_schema IN ('$STAGING_DB','$LOCAL_DB'))
          + (SELECT COUNT(*) FROM information_schema.routines WHERE routine_schema IN ('$STAGING_DB','$LOCAL_DB'));
      ")"

      if [ "$NON_TABLE_COUNT" -eq 0 ]; then
        echo "Atomically swapping $STAGING_TABLES verified tables into '$LOCAL_DB'..."
        lmysql -e "DROP DATABASE IF EXISTS \`$OLD_DB\`; CREATE DATABASE \`$OLD_DB\` CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci;"

        RENAME_CLAUSES=()
        while IFS= read -r tbl; do
          [ -n "$tbl" ] && RENAME_CLAUSES+=("\`$LOCAL_DB\`.\`$tbl\` TO \`$OLD_DB\`.\`$tbl\`")
        done < <(lmysql -N -e "SELECT table_name FROM information_schema.tables WHERE table_schema='$LOCAL_DB' AND table_type='BASE TABLE';")

        while IFS= read -r tbl; do
          [ -n "$tbl" ] && RENAME_CLAUSES+=("\`$STAGING_DB\`.\`$tbl\` TO \`$LOCAL_DB\`.\`$tbl\`")
        done < <(lmysql -N -e "SELECT table_name FROM information_schema.tables WHERE table_schema='$STAGING_DB' AND table_type='BASE TABLE';")

        RENAME_SQL="RENAME TABLE $(IFS=,; echo "''${RENAME_CLAUSES[*]}");"
        lmysql -e "$RENAME_SQL" || fail "atomic_swap_failed" "RENAME TABLE swap into $LOCAL_DB failed"
        lmysql -e "DROP DATABASE IF EXISTS \`$OLD_DB\`; DROP DATABASE IF EXISTS \`$STAGING_DB\`;"
      else
        echo "Schema contains views/triggers/routines ($NON_TABLE_COUNT); loading verified sanitized export into '$LOCAL_DB'..."
        DROPS="$(lmysql -N "$LOCAL_DB" -e "SELECT CONCAT('DROP ', IF(table_type='VIEW','VIEW','TABLE'), ' IF EXISTS \`', table_name, '\`;') FROM information_schema.tables WHERE table_schema='$LOCAL_DB';")"
        if [ -n "$DROPS" ]; then
          { echo "SET FOREIGN_KEY_CHECKS=0;"; echo "$DROPS"; echo "SET FOREIGN_KEY_CHECKS=1;"; } | lmysql "$LOCAL_DB"
        fi
        gunzip -c "$EXPORT_FILE" | lmysql "$LOCAL_DB" || fail "fallback_load_failed" "Failed loading verified sanitized export into $LOCAL_DB"
        lmysql -e "DROP DATABASE IF EXISTS \`$STAGING_DB\`;"
      fi

      printf '%s\n' "$CURRENT_OBJECT" > "$LAST_OBJ_FILE"
      chmod 0644 "$LAST_OBJ_FILE"
      write_status "true" "refreshed" "" "$STAGING_TABLES" "$EXPORT_FILE"
      echo "Refreshed '$LOCAL_DB' ($STAGING_TABLES tables) from $CURRENT_OBJECT."
    '';
  };

  cliWrapper = pkgs.writeShellApplication {
    name = "atlas-refresh-db-snapshot";
    runtimeInputs = with pkgs; [ coreutils systemd ];
    text = ''
      set -euo pipefail
      case "''${1:-}" in
        --status)
          if [ -f "${statusFile}" ]; then
            cat "${statusFile}"
          else
            echo '{"ok":false,"status":"never_run"}'
          fi
          exit 0
          ;;
        --force)
          exec /run/wrappers/bin/sudo -n ${pkgs.systemd}/bin/systemctl start atlas-db-snapshot-refresh-force.service
          ;;
        --no-block)
          exec /run/wrappers/bin/sudo -n ${pkgs.systemd}/bin/systemctl start --no-block atlas-db-snapshot-refresh.service
          ;;
        --force-no-block)
          exec /run/wrappers/bin/sudo -n ${pkgs.systemd}/bin/systemctl start --no-block atlas-db-snapshot-refresh-force.service
          ;;
        ""|--wait)
          /run/wrappers/bin/sudo -n ${pkgs.systemd}/bin/systemctl start atlas-db-snapshot-refresh.service
          [ -f "${statusFile}" ] && cat "${statusFile}"
          ;;
        *)
          echo "Usage: atlas-refresh-db-snapshot [--wait|--no-block|--force|--force-no-block|--status]" >&2
          exit 2
          ;;
      esac
    '';
  };

  baseServiceConfig = {
    Type = "oneshot";
    User = "root";
    Group = "root";
    RuntimeDirectory = "atlas-db-snapshot-loader";
    RuntimeDirectoryMode = "0700";
    StateDirectory = "atlas-db-snapshot-loader";
    StateDirectoryMode = "0755";
    PrivateTmp = true;
    UMask = "0077";
    ExecStart = "${loaderScript}/bin/atlas-db-snapshot-loader";
  };
in
{
  environment.systemPackages = [ cliWrapper ];

  users.groups.${sharedSnapshotGroup} = {};
  users.users.${user}.extraGroups = [ sharedSnapshotGroup ];
  services.jenkins.extraGroups = lib.mkIf config.services.jenkins.enable [ sharedSnapshotGroup ];

  systemd.tmpfiles.settings."10-conductly-snapshots".${sharedSnapshotDir}.d = {
    user = "root";
    group = sharedSnapshotGroup;
    mode = "0750";
  };

  # Narrow, zero-argument NOPASSWD rules so Dustin and Atlas's `/product/environments`
  # refresh control can trigger sanitized snapshot refreshes without ever accessing
  # the root-only GCS backup key or raw dump files.
  security.sudo.extraRules = [
    {
      users = [ user ];
      commands = [
        {
          command = "${pkgs.systemd}/bin/systemctl start atlas-db-snapshot-refresh.service";
          options = [ "NOPASSWD" ];
        }
        {
          command = "${pkgs.systemd}/bin/systemctl start --no-block atlas-db-snapshot-refresh.service";
          options = [ "NOPASSWD" ];
        }
        {
          command = "${pkgs.systemd}/bin/systemctl start atlas-db-snapshot-refresh-force.service";
          options = [ "NOPASSWD" ];
        }
        {
          command = "${pkgs.systemd}/bin/systemctl start --no-block atlas-db-snapshot-refresh-force.service";
          options = [ "NOPASSWD" ];
        }
      ];
    }
  ];

  systemd.services.atlas-db-snapshot-refresh = {
    description = "Download newest Conductly production DB backup from GCS, sanitize, and swap into local MariaDB";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    unitConfig.ConditionPathExists = gcsKeyPath;
    serviceConfig = baseServiceConfig;
  };

  systemd.services.atlas-db-snapshot-refresh-force = {
    description = "Force-reload newest Conductly production DB backup from GCS, sanitize, and swap into local MariaDB";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    unitConfig.ConditionPathExists = gcsKeyPath;
    environment.FORCE_REFRESH = "1";
    serviceConfig = baseServiceConfig;
  };

  systemd.timers.atlas-db-snapshot-refresh = {
    description = "Refresh sanitized local Conductly DB snapshot from GCS 3x/day";
    wantedBy = [ "timers.target" ];
    timerConfig = {
      # 15 minutes after Conductly's 05:00, 12:00, and 17:00 America/New_York backups.
      OnCalendar = [
        "*-*-* 05:15:00 America/New_York"
        "*-*-* 12:15:00 America/New_York"
        "*-*-* 17:15:00 America/New_York"
      ];
      Persistent = true;
      RandomizedDelaySec = "2m";
      Unit = "atlas-db-snapshot-refresh.service";
    };
  };
}
