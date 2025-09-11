FROM rocker/binder

# Build arguments
ARG NB_USER
ARG NB_UID

USER root

# Install R packages
RUN R -e "install.packages(c('tidyverse', 'rrstools'), upgrade = TRUE, dependencies = TRUE, force = TRUE, repos = c('https://nononoexe.r-universe.dev', 'https://cloud.r-project.org'))"

# Copy the project files to the image
COPY --chown=${NB_USER} . /home/rstudio

# Set home directory
ENV HOME=/home/rstudio

# Switch back to non-root user
USER $NB_USER
