################################################################################
# 07_download_images.R
#
# PURPOSE
#   Downloads each species' photo from the SAR Registry into the app's image
#   folder, so the app can show it without calling the registry.
#
# READS    data_processed/all_species_master.rds     (from 02)
# WRITES   app/www/images/<id>.jpg
# NEEDS    00_setup.R
# NOTES    Safe to re-run: files already downloaded are skipped. Images are
#          not re-downloaded if the registry replaces a photo (delete the file).
################################################################################

source("scripts/00_setup.R")
species_master <- readRDS("data_processed/all_species_master.rds")
dir.create("app/www/images", recursive = TRUE, showWarnings = FALSE)

# One row per species that has its own photo. local_file is the name 02 chose 
# (<id>.jpg); species that borrow a sibling's photo (02) use that sibling's 
# file, so they aren't downloaded here.
images <- species_master %>%
  filter(!is.na(imageFileName)) %>%
  transmute(id, common_name,
            image_url = paste0(
              "https://ecprccsarstacct.z9.web.core.windows.net/files/photo/",
              utils::URLencode(imageFileName)),
            local_file = local_image_file)

# Downloads one image. Returns "skipped" if the file already exists, "downloaded" 
# on success, or "failed" (an empty or partial file is deleted so the next run retries it)
download_image <- function(url, file) {
  dest <- file.path("app/www/images", file)
  if (file.exists(dest) && file.size(dest) > 0) return("skipped")
  ok <- tryCatch({
    download.file(url, dest, mode = "wb", quiet = TRUE)
    file.size(dest) > 0
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok && file.exists(dest)) file.remove(dest)
  if (ok) "downloaded" else "failed"
}

# Runs through all images with a progress bar
images$status <- purrr::map2_chr(
  images$image_url, images$local_file, download_image, .progress = TRUE)

message(sprintf(
  "Image download complete: %s images processed (%s downloaded, %s skipped, %s failed).",
  nrow(images),
  sum(images$status == "downloaded"),
  sum(images$status == "skipped"),
  sum(images$status == "failed")))

# List the species whose photos could not be fetched
failed <- images %>% filter(status == "failed")
if (nrow(failed) > 0) {
  message("Failed species: ", paste(failed$common_name, collapse = ", "))
}
