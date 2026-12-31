# Build:
#   docker build -t metalibforge:0.1.0 .
# Run (with app_data persistence):
#   docker run -d --name metalibforge -p 3838:3838 -v "$(pwd)/app_data:/app/app_data" metalibforge:0.1.0

FROM rocker/r-ver:4.4.1

LABEL org.opencontainers.image.title="metaLibForge" \
      org.opencontainers.image.description="R Shiny workflow for constructing in-house LC-MS/MS metabolomics spectral libraries" \
      org.opencontainers.image.source="https://github.com/mzlab-research/MetaLibForge"

ARG NCPUS=4

ENV DEBIAN_FRONTEND=noninteractive \
    APP_PORT=3838 \
    SHINY_HOST=0.0.0.0 \
    JAVA_HOME=/usr/lib/jvm/default-java \
    RENV_CONFIG_CACHE_ENABLED=FALSE \
    RENV_CONFIG_PPM_ENABLED=TRUE \
    RENV_CONFIG_AUTOLOADER_ENABLED=FALSE

# System libraries required by renv.lock packages:
# - default-jdk + R CMD javareconf: rJava / rcdk
# - libopenbabel-dev / openbabel: RMassBank
# - libnetcdf-dev: ncdf4
# - librsvg2-dev / libpng-dev: rsvg / png
# - libglpk-dev / libgmp-dev: igraph
# - libcurl4-openssl-dev / libssl-dev / libxml2-dev: curl / RCurl / openssl / XML / xml2
# - zip / unzip: utils::zip() library bundle export
RUN apt-get update && apt-get install -y --no-install-recommends \
      build-essential \
      gfortran \
      cmake \
      pkg-config \
      ca-certificates \
      curl \
      zip \
      unzip \
      default-jdk \
      libcurl4-openssl-dev \
      libssl-dev \
      libxml2-dev \
      libnetcdf-dev \
      libpng-dev \
      librsvg2-dev \
      libicu-dev \
      libglpk-dev \
      libgmp-dev \
      libuv1-dev \
      libx11-dev \
      libopenbabel-dev \
      openbabel \
      zlib1g-dev \
      libbz2-dev \
      liblzma-dev \
      libzstd-dev \
      libpcre2-dev \
    && rm -rf /var/lib/apt/lists/* \
    && R CMD javareconf

WORKDIR /app

# Copy lock metadata first so R package installation stays cached across app edits.
COPY DESCRIPTION renv.lock ./
COPY renv/settings.json ./renv/settings.json

# Restore locked CRAN and Bioconductor 3.19 packages into the system R library so
# future::multisession workers and testthat share the exact locked environment.
# Retry renv::restore() after pruning corrupt cached tarballs to survive
# transient truncated downloads (e.g. from Bioconductor CDN).
# RMassBank 3.23.0 is no longer served by https://bioc.r-universe.dev, so install
# it from its pinned GitHub RemoteSha recorded in renv.lock.
RUN --mount=type=cache,target=/root/.cache/R/renv \
    NCPUS="${NCPUS}" Rscript -e ' \
      options( \
        timeout = max(600, getOption("timeout")), \
        Ncpus = as.integer(Sys.getenv("NCPUS", "4")) \
      ); \
      install.packages("renv", repos = "https://cloud.r-project.org"); \
      renv::consent(provided = TRUE); \
      for (attempt in seq_len(3L)) { \
        err <- tryCatch({ \
          renv::restore( \
            library = .libPaths()[1L], \
            lockfile = "/app/renv.lock", \
            exclude = "RMassBank", \
            prompt = FALSE \
          ); \
          NULL \
        }, error = function(e) e); \
        if (is.null(err)) break; \
        message(sprintf("renv::restore() attempt %d failed: %s", attempt, conditionMessage(err))); \
        tars <- list.files("/root/.cache/R/renv", pattern = "\\.(tar\\.gz|tgz)$", recursive = TRUE, full.names = TRUE); \
        bad <- tars[vapply(tars, function(f) isTRUE(file.info(f)$size == 0) || system2("gzip", c("-t", f), stdout = FALSE, stderr = FALSE) != 0L, logical(1L))]; \
        if (length(bad)) { \
          message("Removing corrupt cached tarballs: ", paste(basename(bad), collapse = ", ")); \
          unlink(bad) \
        }; \
        if (attempt == 3L) stop(err); \
        Sys.sleep(5) \
      }; \
      lock <- jsonlite::fromJSON("/app/renv.lock", simplifyVector = FALSE); \
      rmb <- lock$Packages$RMassBank; \
      tarball <- file.path(tempdir(), "RMassBank.tar.gz"); \
      url <- sprintf("%s/archive/%s.tar.gz", sub("/+$", "", rmb$RemoteUrl), rmb$RemoteSha); \
      stopifnot(system2("curl", c("-fsSL", "--retry", "5", "--retry-delay", "2", "-o", tarball, url)) == 0L); \
      utils::install.packages(tarball, lib = .libPaths()[1L], repos = NULL, type = "source"); \
      unlink(tarball); \
      stopifnot(as.character(utils::packageVersion("RMassBank")) == rmb$Version); \
      invisible(lapply(c("rJava", "rcdk", "RMassBank", "xcms", "mzR", "shiny", "shinycssloaders"), loadNamespace)); \
      rJava::.jinit() \
    ' && rm -rf /tmp/downloaded_packages /tmp/Rtmp*

COPY . /app

RUN mkdir -p /app/app_data

VOLUME ["/app/app_data"]

EXPOSE 3838

HEALTHCHECK --interval=30s --timeout=5s --start-period=60s --retries=3 \
  CMD curl -fsS "http://127.0.0.1:${APP_PORT}/" >/dev/null || exit 1

CMD ["Rscript", "-e", "shiny::runApp('/app', host = Sys.getenv('SHINY_HOST', '0.0.0.0'), port = as.integer(Sys.getenv('APP_PORT', '3838')), launch.browser = FALSE)"]
