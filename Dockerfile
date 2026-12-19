FROM rocker/shiny:latest

# libmariadb-dev only for DB_DRIVER=mariadb, TeX packages only for the PDF confirmation
RUN apt-get update && apt-get install -y \
    libmariadb-dev \
    texlive-xetex \
    texlive-fonts-recommended \
    lmodern \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c('DBI','pool','RSQLite','RMariaDB','bslib','toastui','DT','yaml','rmarkdown'))"

COPY app.R config.yml confirmation.Rmd /srv/shiny-server/app/

RUN chown -R shiny:shiny /srv/shiny-server/app

# The app is then served at http://localhost:3838/app/
EXPOSE 3838
