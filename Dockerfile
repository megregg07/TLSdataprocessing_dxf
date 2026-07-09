FROM openanalytics/r-ver:4.5.2

RUN echo "\noptions(shiny.port=3838, shiny.host='0.0.0.0')" >> /usr/local/lib/R/etc/Rprofile.site

# Added libssl-dev, libcurl4-openssl-dev, and libxml2-dev for Shiny packages
RUN apt-get update && apt-get install --no-install-recommends -y \
pandoc \
libcairo2-dev \
libxt-dev \
libssl-dev \
libcurl4-openssl-dev \
libxml2-dev \
&& rm -rf /var/lib/apt/lists/*

# Basic shiny functionality
RUN R -q -e "options(warn=2); install.packages(c('shiny', 'shinythemes', 'shinyjs', 'DT'))"

# Install R code
COPY . /app
WORKDIR /app

EXPOSE 3838

CMD ["R", "-q", "-e", "shiny::runApp('/app')"]