# Download the applied-example model fits from Zenodo -----------------------------
#
# Fitting the bandit models (02_01_*.R) takes many hours, so the saved fits are
# archived on Zenodo:
#
#   https://doi.org/10.5281/zenodo.24203448
#
# This script downloads any of the 12 files (9 model fits + 3 participant-ID
# files, ~4 GB in total) that are not already in data/pike_2026/model_fits/,
# which is where 02_02_pike_2026_bandit.qmd reads them from. After running it,
# you can render 02_02_pike_2026_bandit.qmd without running the fitting scripts.
#
# Run it from either the repository root or the applied_example_pike/ folder,
# e.g. `Rscript 02_00_download_model_fits_from_zenodo.R`. Only base R is needed
# to download; loading the fits afterwards needs cmdstanr.
#
# Files already present with the correct checksum are skipped, so the script
# can be re-run safely (e.g. if a download is interrupted). Files present with a
# different checksum (e.g. from refitting the models yourself) are left alone.

zenodo_record = "24203448"

expected_md5 = c(
  "bandit_ids_all.RDS"                       = "824393d3ea756b9a8d77f0f5283aa3dd",
  "bandit_ids_t1t2.RDS"                      = "d9e8d6ff47a542668ea1e72aff1ee691",
  "bandit_splithalf_ids.RDS"                 = "d9e8d6ff47a542668ea1e72aff1ee691",
  "fit_bandit4arm4par_t1.RDS"                = "40931d578ededfc4e0ff102f886f7075",
  "fit_bandit4arm4par_t2.RDS"                = "80ef612c89e4523abbd14f6a7969e11f",
  "fit_bandit4arm4par_fullsample.RDS"        = "24f6aafc34f2c8a9c3e4d304a8fcb596",
  "fit_bandit4arm4par_t1_first.RDS"          = "b2f6c83e175a5c54b14f31a6bce1a454",
  "fit_bandit4arm4par_t1_second.RDS"         = "59a6aa6d0ceda6eab8ebf93704644e07",
  "fit_bandit4arm4par_t2_first.RDS"          = "769c1d7cb9a8f55df86457504cb07776",
  "fit_bandit4arm4par_t2_second.RDS"         = "65df0b12e61c45124c31597afdbba3e5",
  "fit_bandit4arm4par_fullsample_first.RDS"  = "820f78e87ad27a90086002d07cd62e86",
  "fit_bandit4arm4par_fullsample_second.RDS" = "ffbeab5b90e459453c875cd1f1b4528c"
)

# Find the repository root --------------------------------------------------------

if (file.exists(file.path("data", "pike_2026", "bandit.csv"))) {
  repo_root = "."
} else if (file.exists(file.path("..", "data", "pike_2026", "bandit.csv"))) {
  repo_root = ".."
} else {
  stop("Please run this script from the repository root or from the ",
       "applied_example_pike/ folder (e.g. by opening 8_bayes_reliability.Rproj ",
       "in RStudio, or using setwd()).")
}

fits_dir = file.path(repo_root, "data", "pike_2026", "model_fits")
dir.create(fits_dir, showWarnings = FALSE, recursive = TRUE)

# Download missing files -------------------------------------------------------

old_timeout = options(timeout = max(3600, getOption("timeout"))) # large files

status = character(0)

for (file_name in names(expected_md5)) {
  out_file = file.path(fits_dir, file_name)

  if (file.exists(out_file)) {
    if (unname(tools::md5sum(out_file)) == expected_md5[[file_name]]) {
      status[file_name] = "already present"
    } else {
      status[file_name] = "present but differs from Zenodo (left unchanged)"
    }
    next
  }

  message("Downloading ", file_name, " ...")
  url = paste0("https://zenodo.org/records/", zenodo_record, "/files/",
               file_name, "?download=1")
  # download to a temporary name first, so an interrupted download never
  # leaves a partial file under the real name
  tmp_file = paste0(out_file, ".part")
  ok = tryCatch(download.file(url, destfile = tmp_file, mode = "wb", quiet = FALSE) == 0,
                error = function(e) FALSE)

  if (ok && unname(tools::md5sum(tmp_file)) == expected_md5[[file_name]]) {
    file.rename(tmp_file, out_file)
    status[file_name] = "downloaded"
  } else {
    unlink(tmp_file)
    status[file_name] = "FAILED (download incomplete or checksum mismatch)"
  }
}

options(old_timeout)

# Summary -------------------------------------------------------------------------

cat(sprintf("%-42s %s\n", names(status), status), sep = "")

if (any(grepl("^FAILED", status))) {
  stop("Some files could not be downloaded. Re-run this script to retry, or ",
       "download them manually from https://doi.org/10.5281/zenodo.", zenodo_record,
       " into ", fits_dir, ".")
} else if (any(grepl("differs", status))) {
  warning("Some files in ", fits_dir, " differ from the Zenodo versions and were ",
          "left unchanged. If you did not refit these models yourself, delete ",
          "them and re-run this script to download the Zenodo versions.")
} else {
  message("Done. All model fits are in ", fits_dir, ". You can now render ",
          "applied_example_pike/02_02_pike_2026_bandit.qmd.")
}

# END
