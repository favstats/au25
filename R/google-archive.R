# The archived collector also emitted spend = 0 when an advertiser had no
# response. Only records with an identifiable AUD measurement support totals.
google_archive_rows <- function(data) {
  fields <- c("page_id", "advertiser_id", "cntry", "countries.alpha2",
              "entities.name", "number_of_ads", "spend_AUD", "spend")
  if (!is.data.frame(data) || !all(fields %in% names(data)) || !nrow(data))
    stop("Invalid Australian Google archive schema")
  if (anyNA(data$page_id) || anyDuplicated(data$page_id) ||
      !all(toupper(data$countries.alpha2) %in% "AU"))
    stop("Invalid Australian Google archive roster")
  measured <- !is.na(data$spend_AUD)
  unknown <- !measured
  if (any(unknown) && !all(data$spend[unknown] %in% "0" &
                           data$number_of_ads[unknown] %in% "0"))
    stop("Incomplete Google ad spending record")
  x <- data[measured, , drop = FALSE]
  spend <- as.numeric(x$spend_AUD)
  ads <- as.numeric(x$number_of_ads)
  if (!nrow(x) || !all(x$cntry %in% "AU") ||
      !all(x$page_id == x$advertiser_id) || anyNA(x$entities.name) ||
      !all(nzchar(trimws(x$entities.name))) ||
      !all(is.finite(spend) & spend >= 0 & is.finite(ads) & ads >= 0 & ads == floor(ads)))
    stop("Unusable Australian Google ad spending observation")
  dplyr::tibble(Party = x$entities.name, spend = spend, ads = ads) |>
    dplyr::group_by(Party) |>
    dplyr::summarise(Advertisers = dplyr::n(), Ads = sum(ads),
                     `Recorded spend (AUD)` = sum(spend), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(`Recorded spend (AUD)`))
}
