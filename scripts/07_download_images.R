source("scripts/00_setup.R")
species_master <- readRDS("data_processed/all_species_master.rds")
dir.create("app/www/images", recursive = TRUE, showWarnings = FALSE)

images <- species_master %>%
  filter(!is.na(imageFileName)) %>%
  transmute(id, common_name,
            image_url = paste0(
              "https://ecprccsarstacct.z9.web.core.windows.net/files/photo/",
              utils::URLencode(imageFileName)),
            local_file = local_image_file)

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

images$status <- purrr::map2_chr(
  images$image_url, images$local_file, download_image, .progress = TRUE)

message(sprintf(
  "Image download complete: %s images processed (%s downloaded, %s skipped, %s failed).",
  nrow(images),
  sum(images$status == "downloaded"),
  sum(images$status == "skipped"),
  sum(images$status == "failed")))

failed <- images %>% filter(status == "failed")
if (nrow(failed) > 0) {
  message("Failed species: ", paste(failed$common_name, collapse = ", "))
}
