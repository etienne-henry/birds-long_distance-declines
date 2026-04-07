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
source("analyses/01_tracking_data_process.R")

# Raster process ----
source("analyses/02_raster_process.R")

# Calculate migratory distance ----
source("analyses/03_migratory_dist.R")




source("analyses/01_data.R")

source("analyses/02_length-weight.R")

source("analyses/03_plot-length-weight.R")


## Compilation


source("analyses/compilation.R")


# plot figure 3 ----

source("R/99_plots_f.R")
source("analyses/99_figure3.R")