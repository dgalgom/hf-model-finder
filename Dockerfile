# Container image for any Docker host, including Hugging Face Spaces (Docker SDK,
# which expects port 7860). NOTE: not built or tested in the development sandbox.
FROM rocker/r-ver:4.4.1

ENV LANG=C.UTF-8 \
    HFMF_CACHE_DIR=/data/hfmf-cache \
    HFMF_WORKERS=2

RUN apt-get update && apt-get install -y --no-install-recommends \
      libcurl4-openssl-dev libssl-dev zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

RUN Rscript -e 'install.packages(c("shiny","bslib","httr2","curl","jsonlite","cachem","rlang","htmltools","DT","future","promises","testthat"))'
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
