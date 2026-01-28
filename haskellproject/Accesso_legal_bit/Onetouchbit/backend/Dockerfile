# =============================================================================
# Stage 1: Build environment
# =============================================================================
FROM haskell:9.4.8 AS builder

# Install system dependencies for compilation
RUN apt-get update && apt-get install -y --no-install-recommends \
    libpq-dev \
    libsqlite3-dev \
    zlib1g-dev \
    libgmp-dev \
    libffi-dev \
    libncurses5-dev \
    pkg-config \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /build

# Copy dependency files first (cache layer)
COPY stack.yaml package.yaml ./

# Setup GHC and download dependencies (cached if unchanged)
RUN stack setup --system-ghc
RUN stack build --only-dependencies --system-ghc

# Copy source code
COPY . .

# Build optimized binary
RUN stack build --system-ghc --copy-bins --local-bin-path /build/dist

# =============================================================================
# Stage 2: Runtime image
# =============================================================================
FROM debian:bookworm-slim AS runtime

# Install runtime dependencies only
RUN apt-get update && apt-get install -y --no-install-recommends \
    libpq5 \
    libsqlite3-0 \
    libgmp10 \
    libffi8 \
    ca-certificates \
    curl \
    && rm -rf /var/lib/apt/lists/* \
    && useradd -r -s /bin/false appuser

WORKDIR /app

# Copy binary, config, and static files
COPY --from=builder /build/dist/onetouch-claims-exe /app/
COPY --from=builder /build/config /app/config
COPY --from=builder /build/static /app/static

# Set ownership
RUN chown -R appuser:appuser /app

# Switch to non-root user
USER appuser

# Environment defaults
ENV SERVER_HOST=0.0.0.0
ENV SERVER_PORT=8080
ENV DB_TYPE=sqlite
ENV DATABASE_URL=onetouch.db

EXPOSE 8080

# Health check
HEALTHCHECK --interval=30s --timeout=10s --start-period=10s --retries=3 \
    CMD curl -f http://localhost:8080/api/v1/health || exit 1

CMD ["./onetouch-claims-exe"]
