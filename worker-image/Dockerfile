# syntax=docker/dockerfile:1.7
#
# Quartermaster worker image: a headless Herdr server plus everything a
# worker agent uses. No credentials and no state: those arrive at runtime as
# mounts (see README.md). Build from the repository root:
#
#   docker build -f worker-image/Dockerfile -t qm-worker .

ARG DEBIAN=debian:trixie-slim@sha256:a29215f6a35e51e22adffa17f89e9d2ef06214e64a2bad10d765c46aea49f11f
ARG GOLANG=golang:1.26.7-trixie@sha256:978084e7adea0904b6d76cbc9afcb9baeed6ee170eecdc8866566aaa9f22ad0c

# quartermaster is built from a pinned commit, so the image doesn't wait on a
# release and matches what the desktop runs from source.
FROM ${GOLANG} AS quartermaster
ARG QUARTERMASTER_REF=e2620434718903f467ea7239325d2ef2db38d176
RUN git clone --filter=blob:none https://github.com/travisjeffery/herdr-quartermaster /src \
 && git -C /src checkout --detach "${QUARTERMASTER_REF}" \
 && cd /src && CGO_ENABLED=0 go build -trimpath -ldflags "-s -w -X main.version=$(git describe --tags --always)" -o /out/quartermaster . \
 && ln -s quartermaster /out/qm

FROM ${DEBIAN}
ARG TARGETARCH
ARG HERDR_VERSION=0.9.5
ARG HERDR_SHA256_AMD64=14d9e8bc8b4a9e0118d77c32266f76d461f09b40342eb23752960bd89f59929d
ARG HERDR_SHA256_ARM64=17d7536f2da50859523680ef279dffcac8e4a235f4e46fe8da6c2ec44141897c
ARG AGY_VERSION=1.6.2
ARG AGY_BUILD=5702762789470208
ARG AGY_SHA512_AMD64=97ce6d696c04f8cc871a92097c043e0f9d092298963a7ec2af8d9b5f72d83dc2b62ebb067fbf2ab8d4d06bbabb91408504dbfd24f93f557fd39d40088cdae971
ARG AGY_SHA512_ARM64=5c5bdf9015fb5df32726e4e79d87ff19739288135281958f8c79291e2b14421283a454c3933600cc11dc0e4bc905bc62103d09df5b53046604afea968a35d05d
ARG MISE_VERSION=2026.8.11
ARG MISE_SHA256_AMD64=3d825b8341925abb398fba6fd8dcd7d6e92ade6820d892da62992e0765638e66
ARG MISE_SHA256_ARM64=6b7471271a990cbd6a795b24f9df83338aa220c227bf75fd083442e5a728f5f7
# The worker user matches the host user's uid so files on bind mounts keep
# their owner under rootful Docker. Under rootless Docker the entrypoint runs
# as container root (the host user) and drops to this uid.
ARG USER=tj
ARG UID=1000

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      ca-certificates curl git git-lfs openssh-client jq ripgrep less \
      python3 build-essential procps tini util-linux xz-utils unzip zsh \
 && rm -rf /var/lib/apt/lists/*

RUN set -eu; \
    case "${TARGETARCH:-amd64}" in \
      amd64) h=x86_64;  hs="${HERDR_SHA256_AMD64}"; m=x64;   ms="${MISE_SHA256_AMD64}"; ad=linux-x64; af=cli_linux_x64.tar.gz;   as="${AGY_SHA512_AMD64}" ;; \
      arm64) h=aarch64; hs="${HERDR_SHA256_ARM64}"; m=arm64; ms="${MISE_SHA256_ARM64}"; ad=linux-arm; af=cli_linux_arm64.tar.gz; as="${AGY_SHA512_ARM64}" ;; \
      *) echo "unsupported arch ${TARGETARCH}" >&2; exit 1 ;; \
    esac; \
    curl -fsSL "https://github.com/herdrdev/herdr/releases/download/v${HERDR_VERSION}/herdr-linux-${h}" -o /usr/local/bin/herdr; \
    echo "${hs}  /usr/local/bin/herdr" | sha256sum -c -; \
    curl -fsSL "https://github.com/jdx/mise/releases/download/v${MISE_VERSION}/mise-v${MISE_VERSION}-linux-${m}" -o /usr/local/bin/mise; \
    echo "${ms}  /usr/local/bin/mise" | sha256sum -c -; \
    curl -fsSL "https://storage.googleapis.com/antigravity-public/antigravity-cli/${AGY_VERSION}-${AGY_BUILD}/${ad}/${af}" -o /tmp/agy.tar.gz; \
    echo "${as}  /tmp/agy.tar.gz" | sha512sum -c -; \
    tar -xzf /tmp/agy.tar.gz -O antigravity > /usr/local/bin/agy; \
    rm -f /tmp/agy.tar.gz; \
    chmod 0755 /usr/local/bin/herdr /usr/local/bin/mise /usr/local/bin/agy

COPY --from=quartermaster /out/ /usr/local/bin/

# Toolchains go to the system-wide shared directory, which every user's mise
# searches; on-demand installs go to MISE_DATA_DIR on the cache volume.
COPY worker-image/mise.toml /etc/mise/config.toml
ENV MISE_SYSTEM_DATA_DIR=/usr/local/share/mise \
    MISE_YES=1
# Shims live with the system installs so they are on PATH for every user.
RUN mise trust /etc/mise/config.toml && mise install --system \
 && MISE_DATA_DIR=/usr/local/share/mise mise reshim \
 && ls /usr/local/share/mise/shims/claude /usr/local/share/mise/shims/go

RUN useradd --create-home --uid "${UID}" --shell /bin/zsh "${USER}"
# Every directory that holds a volume or bind mount, and its parents, exists
# owned by the worker. Otherwise the runtime creates missing parents as root,
# and a container started straight as the worker (Podman --userns=keep-id)
# can't write under them.
RUN cd "/home/${USER}" && install -d -o "${USER}" -g "${USER}" \
      src worktrees .cache .claude .codex .config .config/herdr .config/muse \
      .config/qm-worker .gemini .gemini/config .local .local/share .ssh

# The dotfiles a worker needs, kept read-only under /opt/dotfiles and linked
# into $HOME by the entrypoint on every start, so a stale volume can't pin
# old config.
COPY .gitconfig /opt/dotfiles/.gitconfig
COPY .claude/CLAUDE.md /opt/dotfiles/.claude/CLAUDE.md
COPY .claude/commands /opt/dotfiles/.claude/commands
COPY .claude/hooks /opt/dotfiles/.claude/hooks
COPY .codex/AGENTS.md .codex/herdr-agent-state.sh /opt/dotfiles/.codex/
COPY .config/muse/plugins /opt/dotfiles/.config/muse/plugins
COPY worker-image/config /opt/dotfiles/worker
COPY worker-image/entrypoint.sh worker-image/smoke.sh /usr/local/bin/

ENV QM_USER=${USER} \
    HERDR_VERSION=${HERDR_VERSION} \
    AGY_VERSION=${AGY_VERSION} \
    HOME=/home/${USER} \
    PATH=/usr/local/share/mise/shims:/usr/local/bin:/usr/bin:/bin \
    MISE_DATA_DIR=/home/${USER}/.cache/mise \
    GOPATH=/home/${USER}/.cache/go \
    npm_config_cache=/home/${USER}/.cache/npm \
    LANG=C.UTF-8

LABEL org.opencontainers.image.source=https://github.com/travisjeffery/dotfiles \
      org.opencontainers.image.description="Quartermaster worker: headless Herdr server and agent toolchain"

ENTRYPOINT ["/usr/bin/tini", "--", "/usr/local/bin/entrypoint.sh"]
# Herdr reports itself ready for saved SSH machines ("detached server daemon")
# only when it leads its own session; -w keeps setsid in the foreground.
CMD ["setsid", "-w", "herdr", "server"]
