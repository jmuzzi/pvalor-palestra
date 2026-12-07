# Palestra "O p-valor além do 0,05" — app Shiny
FROM rocker/r2u:24.04
RUN apt-get update && apt-get install -y --no-install-recommends \
      r-cran-shiny r-cran-bslib r-cran-ggplot2 r-cran-patchwork r-cran-plotly \
      r-cran-pwr r-cran-systemfonts r-cran-ragg r-cran-scales \
    && rm -rf /var/lib/apt/lists/*
RUN useradd -m shiny
WORKDIR /app
COPY app/ /app/
# roda as simulações uma vez no build e guarda o cache
RUN Rscript -e 'source("app.R")' && chown -R shiny /app
USER shiny
EXPOSE 3838
CMD ["Rscript", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
