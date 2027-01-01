# syntax=docker/dockerfile:1

# Stage 1: build Goldfish on Alpine against system tbox / zlib / libcurl / OpenSSL
FROM alpine:latest AS build

ARG HTTP_PROXY
ARG HTTPS_PROXY
ARG http_proxy
ARG https_proxy
ENV HTTP_PROXY=${HTTP_PROXY:-${http_proxy}} \
    HTTPS_PROXY=${HTTPS_PROXY:-${https_proxy}} \
    http_proxy=${http_proxy:-${HTTP_PROXY}} \
    https_proxy=${https_proxy:-${HTTPS_PROXY}} \
    XMAKE_ROOT=y \
    PATH=/usr/lib/ninja-build/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

# Alpine's default "ninja" is samurai (from samurai package), which breaks xmake's
# cmake+ninja invocation. ninja-build installs real ninja into /usr/lib/ninja-build/bin.
RUN apk add --no-cache \
    build-base \
    linux-headers \
    xmake \
    cmake \
    ninja-build \
    pkgconf \
    curl-dev \
    openssl-dev \
    libtbox-dev \
    zlib-dev \
    ca-certificates \
    git

WORKDIR /src

# Copy sources last so dependency layer above is cached across code edits
COPY . .

RUN xmake f -m release -y \
 && xmake b goldfish \
 && bin/gf doc --build-json \
 && xmake install -o /usr/local goldfish

# Stage 2: minimal runtime image
FROM alpine:latest

RUN apk add --no-cache \
    libstdc++ \
    libtbox \
    libcurl \
    libssl3 \
    libcrypto3 \
    zlib \
    ca-certificates \
    git

COPY --from=build /usr/local/bin/gf /usr/local/bin/gf
COPY --from=build /usr/local/share/goldfish /usr/local/share/goldfish
RUN ln -s gf /usr/local/bin/goldfish

# Pre-install gfcode (pi) via `gf get` so `gf pi` works out of the box.
# Proxy build args are optional and only used during this RUN.
ARG HTTP_PROXY
ARG HTTPS_PROXY
ARG http_proxy
ARG https_proxy
RUN export HTTP_PROXY="${HTTP_PROXY:-$http_proxy}" \
           HTTPS_PROXY="${HTTPS_PROXY:-$https_proxy}" \
           http_proxy="${http_proxy:-$HTTP_PROXY}" \
           https_proxy="${https_proxy:-$HTTPS_PROXY}" \
 && gf get -g https://github.com/MoganLab/gfcode.git --force \
 && unset HTTP_PROXY HTTPS_PROXY http_proxy https_proxy

# Non-secret model catalog metadata for minimax-cn (pi's catalog provider requires
# per-model files under models/<provider>/). API key is supplied at runtime via
# MINIMAX_CN_API_KEY environment variable and is never written to the image.
RUN mkdir -p /root/.gf/agent/models/minimax-cn \
 && printf '%s\n' \
  '{' \
  '  "$schema": "https://case-lambda.org/agent/model.schema.json",' \
  '  "id": "MiniMax-M3.1-Flash",' \
  '  "name": "MiniMax-M3.1-Flash",' \
  '  "contextWindow": 1000000,' \
  '  "maxTokens": 524288,' \
  '  "input": ["text", "image"],' \
  '  "reasoning": true,' \
  '  "compat": {"thinkingFormat": "output_config.effort"},' \
  '  "thinkingLevelMap": {' \
  '    "off": null,' \
  '    "minimal": null,' \
  '    "low": "low",' \
  '    "medium": "medium",' \
  '    "high": "high",' \
  '    "xhigh": "xhigh",' \
  '    "max": "max"' \
  '  }' \
  '}' > /root/.gf/agent/models/minimax-cn/MiniMax-M3.1-Flash.json \
 && printf '["minimax-cn"]\n' > /root/.gf/agent/models/providers.json \
 && printf '{"defaultProvider":"minimax-cn","defaultModel":"MiniMax-M3.1-Flash"}\n' > /root/.gf/agent/settings.json

WORKDIR /root
CMD ["gf", "repl"]
