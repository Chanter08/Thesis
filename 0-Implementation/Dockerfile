FROM ubuntu:24.04
RUN apt-get update \
 && apt-get install -y --no-install-recommends ca-certificates curl nginx-light tzdata \
      r-base-core r-cran-nnet r-cran-rsqlite r-cran-jsonlite \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY R/functions.R R/
COPY Data/Raw/ Data/Raw/
COPY Website/ Website/
RUN useradd --system --uid 10001 site && mkdir /state && chown site /state
USER site
VOLUME /state
EXPOSE 8080
# Healthy once the page has data to show, which takes a minute or so on first start.
HEALTHCHECK --interval=30s --start-period=5m CMD curl -fsS -o /dev/null http://localhost:8080/data.json
CMD ["Website/entrypoint.sh"]
