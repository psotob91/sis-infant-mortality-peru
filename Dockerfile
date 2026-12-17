# R 4.6.0 and the packages of renv.lock
FROM rocker/r-ver:4.6.0

RUN apt-get update && apt-get install -y --no-install-recommends \
    cmake git libglpk-dev pandoc libcairo2-dev libcurl4-openssl-dev libfontconfig1-dev libfreetype6-dev libfribidi-dev \
    libharfbuzz-dev libjpeg-dev libnode-dev libpng-dev librsvg2-dev libssl-dev libtiff-dev libwebp-dev \
    libxml2-dev zlib1g-dev fonts-liberation \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /project
COPY renv.lock .Rprofile DESCRIPTION ./
COPY renv/activate.R renv/settings.json renv/
ENV RENV_CONFIG_CACHE_SYMLINKS=FALSE
RUN R -e "renv::restore(prompt = FALSE)"
COPY . .
CMD ["Rscript", "tests/testthat.R"]
