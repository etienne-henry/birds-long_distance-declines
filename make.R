############################################################
#
# make.R: build the project
#
############################################################

# Install packages listed in the DESCRIPTION file ----
devtools::install_deps()

# Load project ----
devtools::load_all()

source("analyses/00_setup.R")

source("analyses/01_data.R")

source("analyses/02_length-weight.R")

source("analyses/03_plot-length-weight.R")