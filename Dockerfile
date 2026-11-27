FROM rocker/shiny:4.4.2

RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

RUN install2.r --error --skipinstalled --ncpus -1 \
    bslib \
    ggplot2 \
    dplyr \
    DT \
    scales

WORKDIR /app
COPY app.R /app/app.R

RUN chown -R 10001:10001 /app

ENV TMPDIR=/tmp
ENV PORT=3838

EXPOSE 3838
USER 10001:10001

CMD ["R", "-e", "shiny::runApp('/app', host='0.0.0.0', port=as.integer(Sys.getenv('PORT', '3838')))"]
