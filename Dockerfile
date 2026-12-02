FROM rocker/tidyverse:4.4.2

WORKDIR /workspace

# Install system dependencies
RUN apt-get update && apt-get install -y \
    git \
    curl \
    jq \
    libssl-dev \
    libcurl4-openssl-dev \
    libxml2-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    && rm -rf /var/lib/apt/lists/*

ENV LIBARROW_MINIMAL=false
ENV NOT_CRAN=true

# Install R packages (rocker/tidyverse 4.4.2 uses Posit binary package manager by default)
RUN install2.r --error --skipinstalled \
    arrow \
    data.table \
    httr \
    httr2 \
    remotes \
    jsonlite \
    rvest \
    lubridate \
    pacman \
    openxlsx \
    xml2 \
    fs \
    countrycode \
    progress \
    cli \
    digest \
    glue \
    vroom \
    prettydoc \
    DT \
    piggyback \
    openssl \
    gh

# Copy R scripts and data into the image
COPY *.R /workspace/
COPY data /workspace/data

# Create necessary directories and permissions
RUN mkdir -p /workspace/historic /workspace/targeting && chmod -R 777 /workspace
