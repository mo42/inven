# Build stage: compile inven with the GHC version pinned by stack.yaml.
FROM debian:bookworm-slim AS build

ARG STACK_VERSION=3.7.1

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      ca-certificates curl g++ gcc git libc6-dev libffi-dev libgmp-dev \
      libnuma-dev libtinfo-dev make netbase xz-utils zlib1g-dev \
 && rm -rf /var/lib/apt/lists/*

RUN arch="$(uname -m)" \
 && curl -fsSL "https://github.com/commercialhaskell/stack/releases/download/v${STACK_VERSION}/stack-${STACK_VERSION}-linux-${arch}.tar.gz" \
    | tar -xz --strip-components=1 -C /usr/local/bin "stack-${STACK_VERSION}-linux-${arch}/stack"

WORKDIR /src

# Dependencies first, so they are cached until stack.yaml or package.yaml change.
COPY stack.yaml stack.yaml.lock package.yaml ./
RUN stack setup && stack build --only-dependencies

COPY . .
RUN stack build --copy-bins --local-bin-path /out

# Runtime stage: just the binary and the libraries it links against.
FROM debian:bookworm-slim

RUN apt-get update \
 && apt-get install -y --no-install-recommends libgmp10 zlib1g \
 && rm -rf /var/lib/apt/lists/* \
 && useradd --system --create-home --uid 1000 inven \
 && mkdir /data && chown inven:inven /data

COPY --from=build /out/inven /usr/local/bin/inven

USER inven
ENV INVEN_DATA_DIR=/data
VOLUME /data
EXPOSE 4200

# As PID 1, inven ignores SIGTERM; the GHC runtime shuts down cleanly on SIGINT.
STOPSIGNAL SIGINT

CMD ["inven", "serve", "--host", "0.0.0.0"]
