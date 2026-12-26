library(dplyr)
library(stringr)
library(arrow)

url <- "https://www.ncei.noaa.gov/data/international-best-track-archive-for-climate-stewardship-ibtracs/v04r01/access/csv/"

endpoints <- c(
  "ibtracs.EP.list.v04r01.csv",
  "ibtracs.NA.list.v04r01.csv",
  "ibtracs.NI.list.v04r01.csv",
  "ibtracs.SA.list.v04r01.csv",
  "ibtracs.SI.list.v04r01.csv",
  "ibtracs.SP.list.v04r01.csv",
  "ibtracs.WP.list.v04r01.csv"
)

out_dir <- "parquet_basins"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

wind_cols <- c(
  "WMO_WIND", "USA_WIND", "TOKYO_WIND", "CMA_WIND", "HKO_WIND",
  "NEWDELHI_WIND", "REUNION_WIND", "BOM_WIND", "NADI_WIND", "WELLINGTON_WIND"
)
pres_cols <- c(
  "WMO_PRES", "USA_PRES", "TOKYO_PRES", "CMA_PRES", "HKO_PRES",
  "NEWDELHI_PRES", "REUNION_PRES", "BOM_PRES", "NADI_PRES", "WELLINGTON_PRES"
)

category_breaks <- c(-Inf, 34, 64, 83, 96, 113, 137, Inf)
category_labels <- c(
  "Tropical Depression",
  "Tropical Storm",
  "Category 1",
  "Category 2",
  "Category 3",
  "Category 4",
  "Category 5"
)

df_list <- list()

for (ep in endpoints) {
  full_url <- paste0(url, ep)
  message("Downloading: ", full_url)
  basin <- str_match(ep, "^ibtracs\\.([A-Z]{2})\\.")[, 2]

  raw_df <- read.csv(full_url, header = TRUE, na.strings = c("", " ", "NA"), check.names = FALSE)
  # Drop the IBTrACS units header row (row 1 after column names)
  raw_df <- raw_df[-1, , drop = FALSE]

  # Ensure all candidate wind/pressure columns exist as numeric before coalescing
  for (col in c(wind_cols, pres_cols)) {
    if (!col %in% names(raw_df)) {
      raw_df[[col]] <- NA_real_
    } else {
      raw_df[[col]] <- suppressWarnings(as.numeric(raw_df[[col]]))
    }
  }

  cleaned_df <- raw_df %>%
    mutate(
      BASIN = {
        basin_chr <- as.character(BASIN)
        basin_chr[is.na(basin_chr) | basin_chr == ""] <- "NA"
        basin_chr
      },
      ISO_TIME = {
        iso_clean <- sub("T", " ", as.character(ISO_TIME))
        iso_clean <- sub("Z$", "", iso_clean)
        as.POSIXct(iso_clean, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
      },
      WindCombined     = suppressWarnings(as.numeric(coalesce(!!!syms(wind_cols)))),
      PressureCombined = suppressWarnings(as.numeric(coalesce(!!!syms(pres_cols)))),
      SEASON           = suppressWarnings(as.numeric(SEASON)),
      LAT              = suppressWarnings(as.numeric(LAT)),
      LON              = suppressWarnings(as.numeric(LON)),
      Category         = cut(
        WindCombined,
        breaks = category_breaks,
        labels = category_labels,
        right = FALSE
      )
    ) %>%
    select(
      any_of(c(
        "SID", "SEASON", "NUMBER", "BASIN", "SUBBASIN", "NAME",
        "ISO_TIME", "NATURE", "LAT", "LON",
        "WindCombined", "PressureCombined", "Category",
        "DIST2LAND", "LANDFALL"
      ))
    )

  df_list[[basin]] <- cleaned_df
  write_parquet(cleaned_df, file.path(out_dir, paste0("ibtracs_", basin, ".parquet")))
}

stopifnot(length(list.files(out_dir, pattern = "\\.parquet$")) == length(endpoints))
