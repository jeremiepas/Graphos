# release-container-and-deb: the Graphos release image. It installs the
# release's Debian package (D1: the gated binary, never rebuilt) on
# debian:bookworm-slim (D3).
#
#   docker build -f packaging/container/Dockerfile \
#     --build-arg VERSION=0.3.6 --build-arg DEB=graphos_0.3.6_amd64.deb \
#     -t graphos:0.3.6 <dir holding the .deb>
#
#   docker run --rm -v "$PWD:/work" graphos:0.3.6 . -o out --no-viz
#
# The base is the Docker official debian:bookworm-slim, pinned by digest and
# pulled from its public ECR mirror (anonymous Docker Hub pulls from the
# GitHub runners fail authorization), as in release.yml.
ARG BASE_IMAGE=public.ecr.aws/docker/library/debian:bookworm-slim@sha256:e67eeead736ff7bbe258ef088bff683635c561b1fcfefad0806c1df4ab49ce0e
FROM ${BASE_IMAGE}

ARG VERSION
ARG DEB
ARG SOURCE=https://github.com/jeremiepas/Graphos
ARG REVISION=unknown

LABEL org.opencontainers.image.title="graphos" \
      org.opencontainers.image.description="Graphos knowledge graph builder" \
      org.opencontainers.image.version="${VERSION}" \
      org.opencontainers.image.source="${SOURCE}" \
      org.opencontainers.image.revision="${REVISION}" \
      org.opencontainers.image.licenses="MIT"

# libc6 is already in the base image and the slim image has no apt lists:
# the install fetches nothing.
COPY ${DEB} /tmp/graphos.deb
RUN apt-get install -y /tmp/graphos.deb \
 && rm -f /tmp/graphos.deb \
 && rm -rf /var/lib/apt/lists/* /var/cache/apt/archives/*.deb \
 && useradd --uid 10001 --user-group --no-create-home --home-dir /work \
      --shell /usr/sbin/nologin graphos \
 && mkdir -p /work && chown graphos:graphos /work

ENV LANG=C.UTF-8
USER 10001:10001
WORKDIR /work
ENTRYPOINT ["graphos"]
CMD ["--help"]
