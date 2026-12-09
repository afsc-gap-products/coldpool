library(coldpool)
library(lubridate)


haul_dat <- dplyr::bind_rows(
  readRDS(file = here::here("data", "AI", "ai_akfin_haul.rds")),
  readRDS(file = here::here("data", "GOA", "goa_akfin_haul.rds")) 
  ) |>
  dplyr::filter(!is.na(GEAR_TEMPERATURE_C))

sample_size_table <- haul_dat |> 
  dplyr::inner_join(
    data.frame(
      SURVEY_DEFINITION_ID = c(47, 52),
      region = c("GOA", "AI")
    ),
    by = "SURVEY_DEFINITION_ID"
  ) |>
  dplyr::group_by(region, YEAR) |>
  dplyr::summarise(
    n = n(),
    max_depth = max(DEPTH_M, na.rm = TRUE),
    min_depth = min(DEPTH_M, na.rm = TRUE),
    min_dt = min(DATE_TIME_START),
    max_dt = max(DATE_TIME_START)
  ) |>
  dplyr::arrange(region, YEAR) |>
  dplyr::mutate(`Depth range (m)` = paste0(min_depth, "–", max_depth),
                Dates = paste0(
                  lubridate::month(min_dt, abbr = TRUE, label = TRUE), " ", lubridate::day(min_dt),
                  "–",
                  lubridate::month(max_dt, abbr = TRUE, label = TRUE), " ", lubridate::day(max_dt)
                )) |>
  dplyr::select(
    Region = region,
    Year = YEAR,
    Hauls = n,
    Dates,
    `Depth range (m)`
  )

sample_size_table

# Exclude 1990 GOA and 1991 AI surveys because of small and very spatially unbalanced sample sizes
# and 1993 GOA because sampling went through September

sample_size_table <- dplyr::filter(sample_size_table, Year >= 1994)

write.csv(
  sample_size_table, 
  file = here::here("plots", "depth_sample_size.csv"),
          row.names = FALSE
  )


