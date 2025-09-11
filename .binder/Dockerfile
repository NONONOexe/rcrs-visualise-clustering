FROM rocker/binder:4.4.2

USER root

# Install R packages
RUN R -e "install.packages(c('tidyverse', 'rrstools'), upgrade = TRUE, dependencies = TRUE, force = TRUE, repos = c('https://nononoexe.r-universe.dev', 'https://cloud.r-project.org'))"

# Switch back to non-root user
USER $NB_USER

# Build arguments
ARG NB_USER
ARG NB_UID

# Copy the project files to the image
COPY --chown=${NB_USER} . /home/rstudio
