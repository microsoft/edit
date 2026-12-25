# syntax=docker/dockerfile:1
# escape=\

ARG BASE_IMAGE=golang:1.23
ARG VERSION

# Build stage
FROM --platform=$BUILDPLATFORM ${BASE_IMAGE} AS build
WORKDIR /src
ENV CGO_ENABLED=0 GOOS=linux \
    LABEL_TEXT="not a LABEL instruction"
COPY --chown=app:app --chmod=0755 go.mod go.sum ./
RUN --mount=type=cache,target=/root/.cache/go-build \
    # Comments between continuation lines are ignored
    go build -ldflags "-X main.version=${VERSION:-dev}" -o /out/app . \
    && echo 'RUN COPY FROM are just words here'

RUN <<EOF
set -e
echo "heredoc body: FROM $HOME"
EOF

from alpine:3.20 as runtime
label org.opencontainers.image.title="app" maintainer='me'
copy --from=build /out/app /usr/local/bin/app
add --checksum=sha256:abc123 https://example.com/file.tar.gz /tmp/
EXPOSE 8080/tcp
USER app
VOLUME ["/data"]
HEALTHCHECK --interval=30s --timeout=3s CMD wget -qO- http://localhost:8080/ || exit 1
ONBUILD RUN echo "triggered"
STOPSIGNAL SIGTERM
SHELL ["/bin/sh", "-c"]
ENTRYPOINT ["/usr/local/bin/app"]
CMD ["--port", "8080"]
