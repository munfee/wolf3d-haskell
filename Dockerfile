ARG GHC_IMAGE=haskell:9.12.4

FROM ${GHC_IMAGE} AS dev

ENV LANG=C.UTF-8
ENV LC_ALL=C.UTF-8

RUN apt-get update && apt-get install -y --no-install-recommends \
  curl git make ca-certificates xz-utils \
  build-essential pkg-config libsdl2-dev libghc-sdl2-dev \
  && rm -rf /var/lib/apt/lists/*

ARG USERNAME=worker
ARG USER_UID=1000
ARG USER_GID=1000

RUN groupadd --gid ${USER_GID} ${USERNAME} \
 && useradd --uid ${USER_UID} --gid ${USER_GID} -m ${USERNAME} -s /bin/bash

USER ${USERNAME}

ENV PATH=/home/${USERNAME}/.local/bin:$PATH

RUN cabal update \
  && cabal install fourmolu hlint ghcid haskell-language-server

WORKDIR /workspace

CMD ["bash"]
