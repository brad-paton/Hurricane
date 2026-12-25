library(dplyr)
library(stringr)
library(arrow)

url <- 'https://www.ncei.noaa.gov/data/international-best-track-archive-for-climate-stewardship-ibtracs/v04r01/access/csv/'

endpoints <- c('ibtracs.EP.list.v04r01.csv',
               'ibtracs.NA.list.v04r01.csv',
               'ibtracs.NI.list.v04r01.csv',
               'ibtracs.SA.list.v04r01.csv',
               'ibtracs.SI.list.v04r01.csv',
               'ibtracs.SP.list.v04r01.csv',
               'ibtracs.WP.list.v04r01.csv')


df_list = list()
out_dir <- "parquet_basins"
dir.create(out_dir, showWarnings = FALSE)

for (i in endpoints){
  
  full_url = paste0(url, i)
  print(full_url)
  basin <- str_match(i, "^ibtracs\\.([A-Z]{2})\\.")[, 2]
  
  
  df_list[[basin]] <- read.csv(header = TRUE, 
                               paste0(url, i)) %>%
    mutate(WindCombined = coalesce(WMO_WIND,
                                   USA_WIND,
                                   TOKYO_WIND,
                                   CMA_WIND,
                                   HKO_WIND, 
                                   NEWDELHI_WIND,
                                   REUNION_WIND,
                                   BOM_WIND,
                                   NADI_WIND,
                                   WELLINGTON_WIND),
           PressureCombined = coalesce(WMO_PRES,
                                       USA_PRES,
                                       TOKYO_PRES,
                                       CMA_PRES,
                                       HKO_PRES,
                                       NEWDELHI_PRES,
                                       REUNION_PRES,
                                       BOM_PRES,
                                       NADI_PRES,WELLINGTON_PRES)) %>%
    select(SID,
           SEASON,
           NUMBER,
           BASIN,
           SUBBASIN,
           NAME,
           ISO_TIME,
           NATURE,
           LAT,
           LON,
           WindCombined,
           PressureCombined,
           DIST2LAND,
           LANDFALL)
  
  write_parquet(df_list[[basin]], file.path(out_dir, paste0("ibtracs_", basin, ".parquet")))
}