# Container image for any Docker host, including Hugging Face Spaces (Docker SDK,
# which expects port 7860). Built and smoke-tested by .github/workflows/ci.yml.
# Keep the R version in step with CI. Older rocker tags install from a frozen CRAN
# snapshot (4.4.1: October 2024), too old for background searches.
FROM rocker/r-ver:4.6.2

ENV LANG=C.UTF-8 \
    HFMF_CACHE_DIR=/data/hfmf-cache \
    HFMF_WORKERS=2

RUN apt-get update && apt-get install -y --no-install-recommends \
      libcurl4-openssl-dev libssl-dev zlib1g-dev libuv1-dev \
    && rm -rf /var/lib/apt/lists/*

RUN Rscript -e 'install.packages(c("shiny","bslib","httr2","curl","jsonlite","cachem","rlang","htmltools","DT","future","promises","testthat"))'
# Fail the build if the snapshot is too old for background searches (see app.R).
RUN Rscript -e 'v <- packageVersion("promises"); if (v < "1.3.3") stop("promises ", v, " < 1.3.3: background searches would be disabled")'
# Binary packages need system libraries (e.g. fs needs libuv). Load every installed
# package so a missing library fails the build instead of the running app.
RUN Rscript -e 'for (p in rownames(installed.packages(priority = "NA"))) loadNamespace(p); invisible(bslib::bs_theme_dependencies(bslib::bs_theme()))'
# Optional: lets the test suite also check generated Python snippets
# RUN apt-get update && apt-get install -y python3-pip && pip3 install --break-system-packages huggingface_hub transformers

RUN useradd -m app && mkdir -p /data/hfmf-cache && chown -R app /data
WORKDIR /home/app/hf-model-finder
COPY --chown=app . .
USER app

# Fail the build if the test suite fails.
RUN Rscript tests/testthat.R

EXPOSE 7860
CMD ["Rscript", "-e", "shiny::runApp('.', host = '0.0.0.0', port = 7860)"]
