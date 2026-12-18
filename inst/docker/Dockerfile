FROM rocker/shiny:4.3.2

RUN install2.r --error shiny bslib DT dplyr writexl haven

COPY . /srv/shiny-server/openstudyapp
RUN R -e "install.packages('/srv/shiny-server/openstudyapp', repos = NULL, type = 'source')"

EXPOSE 3838
CMD ["/usr/bin/shiny-server"]
