# Download the simulation results from Zenodo ------------------------------------
#
# The raw simulation output (one .rds file per HPC job) is too large to keep on
# GitHub, so it is archived on Zenodo:
#
#   https://doi.org/10.5281/zenodo.23340581
#
# This script downloads the archive (~255 MB) and unzips it into results/, which
# is where the analysis scripts (2_study1_2_analysis.R, 3_study2_2_analysis.R,
# 4_study3_2_analysis.R) look for it. You can then run those scripts to reproduce
# the summary tables and figures without re-running the simulations.
#
# Run it from the repository root, e.g. by opening 8_bayes_reliability.Rproj in
# RStudio, or with `Rscript download_simulation_results_from_zenodo.R`.
# Only base R is needed. Files that are already in results/ are not overwritten.

zenodo_url   = "https://zenodo.org/records/23340581/files/8_bayes_reliability_results.zip?download=1"
expected_md5 = "028165ceb11c2050b45ff44b57bbbb12"
zip_file     = "8_bayes_reliability_results.zip"

# Number of files expected in each folder once the archive is unzipped
expected_counts = c(
  study1_results = 1685,
  study2_results = 1436, # 1,435 simulation files + study2_params_list.rds
  study3_results = 15673
)

# Check we are in the repository root -------------------------------------------

if (!file.exists("2_study1_2_analysis.R")) {
  stop("Please run this script from the root folder of the repository ",
       "(the folder containing 2_study1_2_analysis.R), e.g. by opening ",
       "8_bayes_reliability.Rproj in RStudio or using setwd().")
}

# Download ------------------------------------------------------------------------

if (file.exists(zip_file) && unname(tools::md5sum(zip_file)) == expected_md5) {
  message("Found an existing complete copy of ", zip_file, ", skipping download.")
} else {
  message("Downloading simulation results from Zenodo (~255 MB)...")
  old_timeout = options(timeout = max(3600, getOption("timeout")))
  download.file(zenodo_url, destfile = zip_file, mode = "wb")
  options(old_timeout)

  if (unname(tools::md5sum(zip_file)) != expected_md5) {
    stop("The downloaded file's checksum does not match the Zenodo record, so ",
         "the download may be incomplete. Delete ", zip_file, " and try again.")
  }
}

# Unzip into results/ -----------------------------------------------------------
# The archive extracts to results/study1_results/, results/study2_results/ and
# results/study3_results/.

message("Unzipping into results/ ...")
unzip(zip_file, exdir = ".", overwrite = FALSE)

# Check ---------------------------------------------------------------------------

actual_counts = sapply(names(expected_counts), function(folder) {
  length(list.files(file.path("results", folder), pattern = "\\.rds$"))
})

print(data.frame(folder   = names(expected_counts),
                 expected = expected_counts,
                 found    = actual_counts,
                 row.names = NULL))

if (all(actual_counts == expected_counts)) {
  message("Done. You can now run 2_study1_2_analysis.R, 3_study2_2_analysis.R ",
          "and 4_study3_2_analysis.R. You can delete ", zip_file, " if you like.")
} else {
  warning("The number of files in results/ differs from the Zenodo archive. ",
          "If you already had files in results/ (e.g. from re-running the ",
          "simulations), the analysis scripts will read those as well.")
}

# END
