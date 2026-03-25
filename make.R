############################################################
#
# make.R: build the project
#
############################################################

# Install packages listed in the DESCRIPTION file ----
devtools::install_deps()

# Load project ----
devtools::load_all()

# Tracking data process ----
source("analyses/01_")

# Raster process ----
source("analyses/01_migratory_dist.R")

# Calculate migratory distance ----
source("analyses/01_migratory_dist.R")


## Raster process


source("analyses/01_data.R")

source("analyses/02_length-weight.R")

source("analyses/03_plot-length-weight.R")