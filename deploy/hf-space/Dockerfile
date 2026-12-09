# Hugging Face Space (Docker SDK) for HF Model Finder, offline demo mode.
# Builds the app from the GitHub repository at REF, so the Space holds only this
# file and README.md. In the Space, set REF to a commit SHA (pinned, reproducible);
# to update the Space, change it.
# Mirrors the repository's own Dockerfile; keep the two in step.
FROM rocker/r-ver:4.6.2

ARG REPO=https://github.com/dgalgom/hf-model-finder.git
ARG REF=main

ENV LANG=C.UTF-8 \
    HFMF_DEMO=1 \
    HFMF_EVAL_MODE=off \
    HFMF_WORKERS=2 \
    HFMF_CACHE_DIR=/tmp/hfmf-cache

RUN apt-get update && apt-get install -y --no-install-recommends \
      git ca-certificates libcurl4-openssl-dev libssl-dev zlib1g-dev libuv1-dev \
    && rm -rf /var/lib/apt/lists/*

RUN Rscript -e 'install.packages(c("shiny","bslib","httr2","curl","jsonlite","cachem","rlang","htmltools","DT","future","promises","testthat"))'
RUN Rscript -e 'v <- packageVersion("promises"); if (v < "1.3.3") stop("promises ", v, " < 1.3.3: background searches would be disabled")'
# Binary packages need system libraries (e.g. fs needs libuv). Load every installed
# package so a missing library fails the build instead of the running app.
RUN Rscript -e 'for (p in rownames(installed.packages(priority = "NA"))) loadNamespace(p); invisible(bslib::bs_theme_dependencies(bslib::bs_theme()))'

# Spaces run the container as user id 1000.
RUN useradd -m -u 1000 user
USER user
WORKDIR /home/user
RUN git clone "$REPO" app && git -C app checkout --quiet "$REF"
WORKDIR /home/user/app

# Fail the build if the test suite fails.
RUN Rscript tests/testthat.R

EXPOSE 7860
CMD ["Rscript", "-e", "shiny::runApp('.', host = '0.0.0.0', port = 7860)"]
