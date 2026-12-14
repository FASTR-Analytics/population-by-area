# Population by area. Runs on Render (web service, Docker) or a Hugging Face
# Space (Docker SDK).
# rocker/geospatial ships R with sf, terra and the GDAL/GEOS/PROJ libraries.
FROM rocker/geospatial:4.4.2

# Binary packages from Posit Package Manager (rocker sets the repo already)
RUN install2.r --error --skipinstalled \
      shiny leaflet DT callr processx countrycode data.table htmltools \
      httr jsonlite dplyr \
    && rm -rf /tmp/downloaded_packages

# Hugging Face runs the container as UID 1000 (in this image that user is
# "rstudio"). Give it a writable home with the app, its download cache and
# R's temp folder, or the app cannot start.
ENV HOME=/home/user TMPDIR=/tmp
RUN mkdir -p /home/user/app/cache && chown -R 1000:1000 /home/user

WORKDIR /home/user/app
COPY --chown=1000:1000 app.R ./
COPY --chown=1000:1000 R/ R/
COPY --chown=1000:1000 www/ www/

USER 1000
EXPOSE 7860

# The UN WPP key comes from the environment as WPP_API_TOKEN (a secret on the
# host). Render sets PORT; Hugging Face uses 7860.
CMD ["R", "--no-save", "--no-restore", "-e", \
     "shiny::runApp('.', host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '7860')), launch.browser = FALSE)"]
