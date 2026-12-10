# Container image for Model Finder for Ollama (any Docker host; port 7860 as
# for Hugging Face Spaces). Build from this folder:  docker build -t omf .
# Keep the R version in step with CI and the root Dockerfile.
FROM rocker/r-ver:4.6.2

ENV LANG=C.UTF-8 \
    OMF_CACHE_DIR=/data/omf-cache \
    OMF_WORKERS=2

RUN apt-get update && apt-get install -y --no-install-recommends \
      libcurl4-openssl-dev libssl-dev zlib1g-dev libuv1-dev libxml2-dev python3 \
    && rm -rf /var/lib/apt/lists/*

RUN Rscript -e 'install.packages(c("shiny","bslib","httr2","curl","jsonlite","cachem","rlang","htmltools","xml2","DT","future","promises","testthat"))'
# Fail the build if the snapshot is too old for background searches (see app.R).
RUN Rscript -e 'v <- packageVersion("promises"); if (v < "1.3.3") stop("promises ", v, " < 1.3.3: background searches would be disabled")'
# Load every installed package so a missing system library fails the build instead of the running app.
RUN Rscript -e 'for (p in rownames(installed.packages(priority = "NA"))) loadNamespace(p); invisible(bslib::bs_theme_dependencies(bslib::bs_theme()))'

RUN useradd -m app && mkdir -p /data/omf-cache && chown -R app /data
WORKDIR /home/app/ollama-model-finder
COPY --chown=app . .
USER app

# Fail the build if the test suite fails (it runs offline on the demo snapshot).
RUN Rscript tests/testthat.R

EXPOSE 7860
CMD ["Rscript", "-e", "shiny::runApp('.', host = '0.0.0.0', port = 7860)"]
