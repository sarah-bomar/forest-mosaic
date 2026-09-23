raw_photos <- list.files("02_Data/raw/ch1_quadrat_images")
warped_photos <- list.files("02_Data/processed/ch1_warped_quadrat_images")
quadrat_data <- list.files("02_Data/processed/ch1_quadrat_data")

key_to_ground <- function(x) {
  sub("_Ground.*$", "_Ground", basename(x))
}

raw_keys <- key_to_ground(raw_photos)
warped_keys <- key_to_ground(warped_photos)
data_keys <- key_to_ground(quadrat_data)

extra_warped_keys <- setdiff(warped_keys, raw_keys)

list(
  counts = c(
    raw_files = length(raw_photos),
    warped_files = length(warped_photos),
    raw_keys_unique = length(unique(raw_keys)),
    warped_keys_unique = length(unique(warped_keys)),
    extra_warped_keys = length(extra_warped_keys)
  ),
  extra_warped_keys = head(sort(extra_warped_keys), 100)
)

raw_not_warped_keys <- setdiff(raw_keys, warped_keys)

list(
  raw_not_warped_count = length(raw_not_warped_keys),
  raw_not_warped_keys = head(sort(raw_not_warped_keys), 100)
)

extra_data_keys <- setdiff(data_keys, warped_keys)

list(
  counts = c(
    data_files = length(quadrat_data),
    warped_files = length(warped_photos),
    data_keys_unique = length(unique(data_keys)),
    warped_keys_unique = length(unique(warped_keys)),
    extra_data_keys = length(extra_data_keys)
  ),
  extra_data_keys = head(sort(extra_data_keys), 100)
)

extra_warped_v_data_keys <- setdiff(warped_keys, data_keys)

list(
  counts = c(
    warped_files = length(warped_photos),
    data_files = length(quadrat_data),
    warped_keys_unique = length(unique(warped_keys)),
    data_keys_unique = length(unique(data_keys)),
    extra_warped_v_data_keys = length(extra_warped_v_data_keys)
  ),
  extra_warped_v_data_keys = head(sort(extra_warped_v_data_keys), 100)
)
