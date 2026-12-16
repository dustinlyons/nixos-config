# GitHub Runner (also the Jenkins CI image) for x86_64 Linux
# Based on Ubuntu 22.04 with Git LFS support
#
# PHP_VERSION picks the ondrej/php build. Tag the image to match, e.g.
#   docker build --build-arg PHP_VERSION=8.4 -t github-runner-php84:latest .
#   docker build --build-arg PHP_VERSION=8.2 -t github-runner-php82:latest .
# and point runnerImage in ../github-runner.nix at the tag to run.

FROM ubuntu:22.04

ARG PHP_VERSION=8.4

# Prevent interactive prompts during package installation
ENV DEBIAN_FRONTEND=noninteractive

# Install basic dependencies
RUN apt-get update && apt-get install -y \
    curl \
    git \
    git-lfs \
    jq \
    wget \
    unzip \
    zip \
    sudo \
    ca-certificates \
    gnupg \
    lsb-release \
    software-properties-common \
    apt-transport-https \
    rsync

# Initialize git-lfs
RUN git lfs install --system

# Add PHP repository and install PHP ${PHP_VERSION}. pcov (not xdebug) is the
# coverage driver: Atlas's targeted E2E coverage and pest --coverage both use it,
# and a loaded xdebug slows every composer/artisan call in CI.
RUN add-apt-repository -y ppa:ondrej/php && \
    apt-get update && \
    apt-get install -y \
    php${PHP_VERSION} \
    php${PHP_VERSION}-cli \
    php${PHP_VERSION}-common \
    php${PHP_VERSION}-mysql \
    php${PHP_VERSION}-zip \
    php${PHP_VERSION}-gd \
    php${PHP_VERSION}-mbstring \
    php${PHP_VERSION}-curl \
    php${PHP_VERSION}-xml \
    php${PHP_VERSION}-bcmath \
    php${PHP_VERSION}-intl \
    php${PHP_VERSION}-soap \
    php${PHP_VERSION}-sqlite3 \
    php${PHP_VERSION}-pgsql \
    php${PHP_VERSION}-redis \
    php${PHP_VERSION}-pcov \
    php${PHP_VERSION}-dev && \
    update-alternatives --set php /usr/bin/php${PHP_VERSION}

# Install Composer (latest stable 2.x; the deploy workflows' COMPOSER_AUTH note
# explains why an old composer here once wedged staging)
RUN curl -sS https://getcomposer.org/installer | php -- --install-dir=/usr/local/bin --filename=composer

# New Relic CLI (deploy markers)
RUN curl -Ls https://download.newrelic.com/install/newrelic-cli/scripts/install.sh | bash && \
    newrelic version

# Install Node.js 24.x
# Vite 8 / Vitest 4 (used by conductly) require Node >=20.19 || >=22.12; pin to
# 24.x to match the rest of this repo (nodejs_24) and stay clear of that floor.
RUN curl -fsSL https://deb.nodesource.com/setup_24.x | bash - && \
    apt-get install -y nodejs && \
    npm install -g yarn

# Install Docker CLI
RUN curl -fsSL https://get.docker.com | sh

# Install GitHub CLI (gh) from the official apt repository
RUN curl -fsSL https://cli.github.com/packages/githubcli-archive-keyring.gpg -o /usr/share/keyrings/githubcli-archive-keyring.gpg && \
    chmod go+r /usr/share/keyrings/githubcli-archive-keyring.gpg && \
    echo "deb [arch=$(dpkg --print-architecture) signed-by=/usr/share/keyrings/githubcli-archive-keyring.gpg] https://cli.github.com/packages stable main" > /etc/apt/sources.list.d/github-cli.list && \
    apt-get update && \
    apt-get install -y gh

# Install database clients
RUN apt-get install -y \
    mysql-client \
    postgresql-client \
    redis-tools

# Install Playwright dependencies
# These are all the packages that were being installed during the test run
RUN apt-get update && apt-get install -y \
    # Core browser dependencies
    xvfb \
    fonts-ipafont-gothic \
    libfribidi0 \
    xkb-data \
    libdrm-common \
    libdrm2 \
    fontconfig \
    fonts-freefont-ttf \
    fonts-liberation \
    fonts-noto-color-emoji \
    fonts-tlwg-loma-otf \
    fonts-unifont \
    fonts-wqy-zenhei \
    libasound2-data \
    libasound2 \
    libatk1.0-data \
    libatk1.0-0 \
    libxi6 \
    libatspi2.0-0 \
    libatk-bridge2.0-0 \
    libavahi-common-data \
    libavahi-common3 \
    libavahi-client3 \
    libpixman-1-0 \
    libxcb-render0 \
    libxcb-shm0 \
    libxrender1 \
    libcairo2 \
    libcups2 \
    libdatrie1 \
    libdrm-amdgpu1 \
    libpciaccess0 \
    libdrm-intel1 \
    libdrm-nouveau2 \
    libdrm-radeon1 \
    libfontenc1 \
    libwayland-server0 \
    libxcb-randr0 \
    libgbm1 \
    libglapi-mesa \
    libllvm15 \
    libsensors-config \
    libsensors5 \
    libxcb-dri3-0 \
    libgl1-mesa-dri \
    libx11-xcb1 \
    libxcb-dri2-0 \
    libxcb-glx0 \
    libxcb-present0 \
    libxcb-sync1 \
    libxcb-xfixes0 \
    libxfixes3 \
    libxshmfence1 \
    libxxf86vm1 \
    libglx-mesa0 \
    libgraphite2-3 \
    libharfbuzz0b \
    x11-common \
    libice6 \
    libnspr4 \
    libnss3 \
    libthai-data \
    libthai0 \
    libpango-1.0-0 \
    libsm6 \
    libwayland-client0 \
    libxt6 \
    libxmu6 \
    libxaw7 \
    libxcomposite1 \
    libxdamage1 \
    libxfont2 \
    libxkbcommon0 \
    libxkbfile1 \
    libxrandr2 \
    x11-xkb-utils \
    xfonts-encodings \
    xfonts-utils \
    xfonts-cyrillic \
    xfonts-scalable \
    xserver-common \
    libglvnd0 \
    libglx0 \
    libgl1 \
    # Additional dependencies for Playwright
    libgtk-3-0 \
    libgdk-pixbuf-2.0-0 \
    libdbus-glib-1-2 \
    libxss1 \
    libegl1 \
    libgles2 \
    libnotify4 \
    libxtst6

# Create runner user
RUN useradd -m -s /bin/bash runner && \
    usermod -aG sudo,docker runner && \
    echo "runner ALL=(ALL) NOPASSWD:ALL" >> /etc/sudoers

# Pre-install Playwright browsers as the runner user
# This will download the browsers during the image build instead of during test runs
USER runner
WORKDIR /home/runner
RUN npx playwright install chromium firefox webkit

# Switch back to root to install system dependencies
USER root
RUN npx playwright install-deps

# Install GitHub Runner for x86_64
RUN cd /home/runner && \
    RUNNER_VERSION=$(curl -s https://api.github.com/repos/actions/runner/releases/latest | grep tag_name | cut -d '"' -f 4 | sed 's/^v//') && \
    curl -L -O https://github.com/actions/runner/releases/download/v${RUNNER_VERSION}/actions-runner-linux-x64-${RUNNER_VERSION}.tar.gz && \
    tar xzf actions-runner-linux-x64-${RUNNER_VERSION}.tar.gz && \
    rm actions-runner-linux-x64-${RUNNER_VERSION}.tar.gz && \
    chown -R runner:runner /home/runner && \
    /home/runner/bin/installdependencies.sh

# Clean up
RUN apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# Create directories
RUN mkdir -p /home/runner/.composer && \
    chown -R runner:runner /home/runner/.composer

# Switch to runner user
USER runner
WORKDIR /home/runner

# Set environment variables
ENV COMPOSER_HOME=/home/runner/.composer
ENV PATH="/home/runner/.composer/vendor/bin:${PATH}"

# Create entrypoint script
RUN echo '#!/bin/bash\n\
set -e\n\
\n\
echo "Starting GitHub runner..."\n\
echo "Runner: ${RUNNER_NAME}"\n\
echo "Scope: ${RUNNER_SCOPE}"\n\
\n\
# Check Docker access. The host passes its docker GID via --group-add\n\
# (see github-runner.nix); do NOT chmod the socket here: it is the host\n\
# socket bind-mounted in, and opening it to everyone opens it on the host.\n\
if ! docker version > /dev/null 2>&1; then\n\
  echo "ERROR: Cannot access Docker daemon (is --group-add <host docker gid> set?)"\n\
  exit 1\n\
fi\n\
\n\
if [ -z "${RUNNER_NAME}" ]; then\n\
  echo "RUNNER_NAME environment variable is not set"\n\
  exit 1\n\
fi\n\
\n\
# The host (github-runner.nix) exchanges the org PAT for a single-use\n\
# registration token and passes only RUNNER_TOKEN in. The PAT itself must\n\
# never enter this container: /proc/1/environ keeps the original environment\n\
# and is readable by the runner user, so any job could read it back.\n\
if [ -z "${RUNNER_TOKEN}" ]; then\n\
  echo "RUNNER_TOKEN environment variable is not set"\n\
  exit 1\n\
fi\n\
\n\
# Configure based on scope\n\
if [ "${RUNNER_SCOPE}" = "org" ]; then\n\
  if [ -z "${ORG_NAME}" ]; then\n\
    echo "ORG_NAME required for org runners"\n\
    exit 1\n\
  fi\n\
  echo "Configuring runner for organization ${ORG_NAME}"\n\
  RUNNER_URL="https://github.com/${ORG_NAME}"\n\
else\n\
  if [ -z "${REPO_URL}" ]; then\n\
    echo "REPO_URL required for repo runners"\n\
    exit 1\n\
  fi\n\
  echo "Configuring runner for repository ${REPO_URL}"\n\
  RUNNER_URL="${REPO_URL}"\n\
fi\n\
\n\
# Configure the runner. --ephemeral: take exactly one job, deregister, exit.\n\
# The host restarts the container (fresh filesystem, fresh token) for the\n\
# next job, so nothing a job leaves behind survives into the next one.\n\
./config.sh \\\n\
  --url "${RUNNER_URL}" \\\n\
  --token "${RUNNER_TOKEN}" \\\n\
  --name "${RUNNER_NAME}" \\\n\
  --labels "${LABELS:-self-hosted,linux,x64}" \\\n\
  --work "${RUNNER_WORKDIR:-_work}" \\\n\
  --unattended \\\n\
  --ephemeral \\\n\
  --replace\n\
\n\
# Cleanup function. After a completed ephemeral job the runner has already\n\
# deregistered itself, so this only matters when the container is stopped\n\
# mid-idle; ignore the error in the normal case.\n\
cleanup() {\n\
  echo "Removing runner..."\n\
  ./config.sh remove --unattended --token "${RUNNER_TOKEN}" || true\n\
}\n\
\n\
trap cleanup EXIT\n\
\n\
# Run the runner\n\
./run.sh\n\
' > /home/runner/entrypoint.sh && chmod +x /home/runner/entrypoint.sh

ENTRYPOINT ["/home/runner/entrypoint.sh"]
