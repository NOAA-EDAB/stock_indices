#' plot b/bmsy and f/fmsy over time by species
#'
#' use stocksmart database
#'

pull_data <- TRUE
if (pull_data) {
  # pull all itis codes in the Northeat
  itis_codes <- stocksmart::stock_assessment_summary |>
    dplyr::filter(grepl("Northeast", regional_ecosystem)) |>
    dplyr::filter(!is.na(itis)) |>
    dplyr::pull(itis) |>
    unique()

  # Pulls the latest data for all northeast stocks
  # This will take a few minutes
  ne_stocks <- stocksmart::get_species_stock_data(itis = itis_codes)

  # reduces dataset dimensions
  northeast_stocks <- ne_stocks$stock_refs |>
    dplyr::filter(grepl("Northeast", regional_ecosystem)) |>
    dplyr::distinct(stock_name, stock_id, itis, jurisdiction, science_center)
} else {
  # Alternatively, if you install the latest version of stocksmart this is quicker
  # pull all northeast stock
  pak::pak("NOAA-EDAB/stocksmart")
  northeast_stocks <- stocksmart::stock_assessment_summary |>
    dplyr::filter(grepl("Northeast", regional_ecosystem)) |>
    dplyr::distinct(stock_name, stock_id, itis, jurisdiction, science_center)
}

all_bio <- NULL
all_mort <- NULL
# loop over all stocks ato pull timeseries of b/bmsy and f/fmsy
for (istock in 1:nrow(northeast_stocks)) {
  species_stock <- northeast_stocks[istock, ]
  bio <- stocksmart::get_reference_points(
    stock = species_stock$stock_id,
    ref_point = "b_over_bmsy"
  ) |>
    dplyr::mutate(stock = species_stock$stock_name)
  fmort <- stocksmart::get_reference_points(
    stock = species_stock$stock_id,
    ref_point = "f_over_fmsy"
  ) |>
    dplyr::mutate(stock = species_stock$stock_name)

  # store all data in tidy format
  all_bio <- rbind(all_bio, bio)
  all_mort <- rbind(all_mort, fmort)
}


## Make plots
# B/BMSY by species over time
p1 <- ggplot2::ggplot(data = all_bio) +
  ggplot2::geom_line(
    ggplot2::aes(x = assessment_year, y = b_over_bmsy),
    linewidth = 1
  ) +
  ggplot2::facet_wrap(~stock) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1)
  ) +
  ggplot2::ggtitle("B/BMSY for Managed stocks in the Northeast") +
  ggplot2::geom_hline(yintercept = 1)

p1
#p1 <- plotly::ggplotly(p)

# F/FMSY
p2 <- ggplot2::ggplot(data = all_mort) +
  ggplot2::geom_line(
    ggplot2::aes(x = assessment_year, y = f_over_fmsy),
    linewidth = 1
  ) +
  ggplot2::facet_wrap(~stock) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1)
  ) +
  ggplot2::ggtitle("F/FMSY for Managed stocks in the Northeast") +
  ggplot2::geom_hline(yintercept = 1, linetype = "dashed")


#p2 <- plotly::ggplotly(p)
p2
