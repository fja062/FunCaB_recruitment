# data curation plan
transformation_plan <- list(
  
  # mean climate
  tar_target(
    name = gridded_climate,
    command = {
      dat <- gridded_climate_raw |>
        filter(variable %in% c("temperature", "precipitation"),
               year(date) %in% c(2008:2019)) |>
        pivot_wider(names_from = variable, values_from = value) |>
        mutate(year = year(date))
      
      left_join(dat |>
                  group_by(year, siteID) |>
                  summarise(precipitation = sum(precipitation, na.rm = TRUE)) |>
                  ungroup() |>
                  group_by(siteID) |>
                  summarise(precipitation = mean(precipitation, na.rm = TRUE)),
                dat |>
                  mutate(month = month(date)) |>
                  filter(month %in% c(6, 7, 8)) |>
                  group_by(year, month, siteID) |>
                  summarise(temperature = mean(temperature)) |>
                  ungroup() |>
                  group_by(siteID) |>
                  summarise(temperature = mean(temperature)),
                by = "siteID")
      
    }
  ),
  
  # Daily Tmin and Tmax from the site-temperature loggers
  tar_target(
    name = daily_temperature,
    command = {
      site_temperature_raw |>
        filter(
          logger %in% c("temp200cm", "temp30cm"),
          !is.na(value)
        ) |>
        mutate(
          date = as.Date(date),
          siteID = case_when(
            site == "Ovstedal" ~ "Ovstedalen",
            site == "Skjellingahaugen" ~ "Skjelingahaugen",
            site == "Ulvhaugen" ~ "Ulvehaugen",
            TRUE ~ site
          )
        ) |>
        group_by(siteID, date, logger) |>
        summarise(
          tmin = min(value, na.rm = TRUE),
          tmax = max(value, na.rm = TRUE),
          .groups = "drop"
        ) |>
        tidyr::pivot_wider(
          names_from = logger,
          values_from = c(tmin, tmax),
          names_glue = "{.value}_{logger}"
        ) |>
        transmute(
          siteID,
          date,
          # Prefer 200 cm; use 30 cm only when 200 cm is missing.
          tmin = coalesce(tmin_temp200cm, tmin_temp30cm),
          tmax = coalesce(tmax_temp200cm, tmax_temp30cm)
        )
    }
  ),
  
  # Aggregate gridded daily precipitation by site and date
  tar_target(
    name = daily_precipitation,
    command = {
      gridded_climate_raw |>
        filter(variable == "precipitation") |>
        mutate(
          date = as.Date(date),
          siteID = case_when(
            siteID == "Ovstedal" ~ "Ovstedalen",
            siteID == "Skjellingahaugen" ~ "Skjelingahaugen",
            siteID == "Ulvhaugen" ~ "Ulvehaugen",
            TRUE ~ siteID
          )
        ) |>
        group_by(siteID, date) |>
        summarise(
          precipitation = if (all(is.na(value))) {
            NA_real_
          } else {
            sum(value, na.rm = TRUE)
          },
          .groups = "drop"
        )
    }
  ),
  
  # Weekly SPEI calculated separately for each site
  tar_target(
    name = weekly_spei,
    command = {
      # Site latitudes for Hargreaves PET
      site_latitude <- site_info_raw |>
        transmute(
          siteID,
          latitude = Latitude
        ) |>
        distinct()
      
      # Combine precipitation and logger temperatures
      daily_climate <- daily_precipitation |>
        left_join(daily_temperature, by = c("siteID", "date")) |>
        left_join(site_latitude, by = "siteID")
      
      daily_climate |>
        group_by(siteID) |>
        group_modify(function(.x, .y) {
          x <- .x |>
            arrange(date)
          
          latitude <- x$latitude[which(!is.na(x$latitude))[1]]
          
          if (length(latitude) == 0 || is.na(latitude)) {
            stop("Missing latitude for site: ", .y$siteID)
          }
          
          # Create an uninterrupted daily calendar for this site.
          x <- x |>
            select(date, precipitation, tmin, tmax) |>
            tidyr::complete(
              date = seq(min(date), max(date), by = "day")
            ) |>
            mutate(
              year = lubridate::year(date),
              doy = lubridate::yday(date)
            )
          
          # SPEI weekly periods are based on complete calendar years.
          full_years <- x |>
            group_by(year) |>
            summarise(
              first_date = min(date),
              last_date = max(date),
              .groups = "drop"
            ) |>
            filter(
              first_date <= as.Date(sprintf("%d-01-01", year)),
              last_date >= as.Date(sprintf("%d-12-31", year))
            ) |>
            pull(year)
          
          x <- x |>
            filter(year %in% full_years)
          
          if (nrow(x) == 0) {
            return(tibble::tibble())
          }
          
          latitude_rad <- latitude * pi / 180
          
          x <- x |>
            mutate(
              dr = 1 + 0.033 * cos(2 * pi * doy / 365),
              solar_declination = 0.409 * sin(2 * pi * doy / 365 - 1.39),
              sunset_angle = acos(
                pmax(-1, pmin(
                  1,
                  -tan(latitude_rad) * tan(solar_declination)
                ))
              ),
              ra = (24 * 60 / pi) * 0.0820 * dr * (
                sunset_angle * sin(latitude_rad) * sin(solar_declination) +
                  cos(latitude_rad) * cos(solar_declination) *
                  sin(sunset_angle)
              )
            )
          
          # Daily Hargreaves reference evapotranspiration (mm/day).
          eto <- SPEI::hargreaves(
            Tmin = x$tmin,
            Tmax = x$tmax,
            lat = latitude,
            Ra = x$ra,
            verbose = FALSE,
            na.rm = TRUE
          )
          
          x <- x |>
            mutate(
              eto = as.numeric(eto),
              water_balance = precipitation - eto,
              # Weeks 1–51 are seven days; week 52 includes year-end days.
              week = pmin((doy - 1L) %/% 7L + 1L, 52L)
            )
          
          # Sum daily water balance into weeks. A week is NA if any daily
          # precipitation or temperature input is missing.
          weekly <- x |>
            group_by(year, week) |>
            summarise(
              week_start = as.Date(
                sprintf("%d-01-01", first(year))
              ) + 7L * (first(week) - 1L),
              expected_days = if (first(week) == 52L) {
                as.integer(
                  as.Date(sprintf("%d-12-31", first(year))) -
                    as.Date(sprintf("%d-01-01", first(year))) + 1
                ) - 51L * 7L
              } else {
                7L
              },
              observed_days = n_distinct(date),
              water_balance = if (
                observed_days == expected_days &&
                all(
                  !is.na(precipitation) &
                  !is.na(tmin) &
                  !is.na(tmax) &
                  !is.na(eto) &
                  !is.na(water_balance)
                )
              ) {
                sum(water_balance)
              } else {
                NA_real_
              },
              .groups = "drop"
            ) |>
            tidyr::complete(
              year = full_years,
              week = 1:52
            ) |>
            arrange(year, week)
          
          # SPEI uses frequency = 52 for weekly data.
          water_balance_ts <- stats::ts(
            weekly$water_balance,
            start = c(min(weekly$year), 1),
            frequency = 52
          )
          
          for (scale in c(1, 4, 13, 52)) {
            fit <- SPEI::spei(
              water_balance_ts,
              scale = scale,
              na.rm = TRUE
            )
            
            weekly[[paste0("spei_", scale, "w")]] <-
              as.numeric(fit$fitted)
          }
          
          weekly |>
            mutate(
              period_midpoint = week_start +
                as.integer((expected_days - 1L) %/% 2L)
            )
        }) |>
        ungroup()
    }
  ),
  
  # Monthly summaries of the weekly indices for joining to recruitment data
  tar_target(
    name = weekly_spei_monthly,
    command = {
      weekly_spei |>
        mutate(
          year = lubridate::year(period_midpoint),
          month = lubridate::month(period_midpoint)
        ) |>
        group_by(siteID, year, month) |>
        summarise(
          spei_1w = if (all(is.na(spei_1w))) NA_real_ else mean(spei_1w, na.rm = TRUE),
          spei_4w = if (all(is.na(spei_4w))) NA_real_ else mean(spei_4w, na.rm = TRUE),
          spei_13w = if (all(is.na(spei_13w))) NA_real_ else mean(spei_13w, na.rm = TRUE),
          spei_52w = if (all(is.na(spei_52w))) NA_real_ else mean(spei_52w, na.rm = TRUE),
          .groups = "drop"
        )
    }
  )#,
#  
#  # prep biomass
#  tar_target(
#    name = biomass,
#    command = removed_biomass_raw |>
#      # Clean 2018 Ovstedalen duplicates
#      clean_ovstedalen_2018_duplicates() |>
#      mutate(plotID = if_else(
#        treatment == "GF" & str_detect(plotID, "FG"),
#        str_replace(plotID, "FG", "GF"),
#        plotID)) %>%
#      # fix blockID
#      funcabization(., convert_to = "Funder") %>%
#      make_fancy_data(., gridded_climate, fix_treatment = TRUE)
#  ),
#  
#
#  # standing biomass for 2016 controls
#  ### PROBLEM WITH THIS DATA, ONE DUPLICATE???
#  tar_target(
#    name = standing_biomass,
#    command = biomass |>
#      # control plots in 2016
#      filter(fg_removed == "XC") |>
#      rename(standing_biomass = biomass)
#  ),
#  
#  
#  # make community data, impute missing cover values, construct FG cover coefficients
#  tar_target(
#    name = community,
#    command = fg_cleaning(community_raw, gridded_climate
#                          #, species_corrections_raw
#                          ) %>%
#      make_fg_cover_coefficients()
#  ),
#  
#  # clean funcab recruitment data
#  tar_target(
#    name = funcab_recruitment,
#    command = 
#      # standardise dataset
#      funcab_recruitment_raw |> 
#      prepare_funcab_recruitment() %>%
#      funcabization(., convert_to = "Funder") %>%
#      make_fancy_data(., gridded_climate, fix_treatment = TRUE) %>% 
#      clean_funcab_recruitment(., community) |>
#      # select controls and bare plots
#      filter(fg_removed %in% c("FGB", "C")) |> 
#      #create treatment variable
#      mutate(fg_removed = if_else(fg_removed == "FGB", "Gap", "Intact")) |> 
#      select(-comment, -functional_group) |> 
#      # prep for merge with seedclim data
#      mutate(plotID = if_else(!is.na(turfID), paste(blockID,"RTC", sep = ""), plotID))
#  ),
#
#    # clean seedclim recruitment data
#  tar_target(
#    name = seedclim_recruitment,
#    command = 
#      # standardise dataset
#      seedclim_recruitment_raw |> 
#      clean_seedclim_recruitment() %>%
#      #funcabization(., convert_to = "Funder") %>%
#      make_fancy_data(., gridded_climate, fix_treatment = TRUE) |> 
#      rename(seedID = ID)
#  ),
#
#      # join funcab and seedclim recruitment data
#  tar_target(
#    name = combined_recruitment,
#    command = 
#      # standardise dataset
#      seedclim_recruitment |> 
#      tidylog::full_join(funcab_recruitment) |> 
#      group_by(siteID, blockID, plotID, season, year) |> 
#      mutate(count = sum(count)) |> 
#      ungroup() |> 
#      # impute missing month values
#      group_by(siteID, season, year) |> 
#      mutate(month = if_else(season == "early", 7, month),
#             month = if_else(is.na(month), first(month), month),
#             month = if_else(is.na(month), last(month), month)) |> 
#      ungroup() |> 
#      select(-date) |> 
#      # join to SPEI data
#      tidylog::left_join(spei_raw |>  select(-season, -date), by = join_by(siteID, year, month)) |> 
#      rename(treatment = fg_removed)
#      #funcabization(., convert_to = "Funder") %>%
#      #make_fancy_data(., gridded_climate, fix_treatment = TRUE)
#  ),
#
#  tar_target(
#    name = data_prepped,
#    command = prepare_data(combined_recruitment)
#  ),
#  
#  # prep cover
#  tar_target(
#    name = cover_data,
#    command = community |>
#      # remove extra plots in 2016
#      filter(fg_removed != "XC") |>
#      select(year:fg_removed, species, cover, functional_group, temperature_level:fg_remaining)
#  ),
#  
#  tar_target(
#    name = fg_cover,
#    command = community |>
#      # remove extra plots in 2016
#      filter(fg_removed != "XC") |>
#      select(year:fg_removed, vegetation_height, moss_height, total_graminoids, total_forbs, total_bryophytes) |#>
#      tidylog::distinct() |>
#      #remove duplicates
#      dplyr::mutate(n = dplyr::n(), .by = c(year, siteID, blockID, plotID, removal, fg_removed)) |>
#      tidylog::filter(!c(n == 2 & is.na(total_graminoids))) |>
#      # remove last duplicate
#      filter(!c(year == 2019 & plotID == "Alr3C" & total_bryophytes == 2))
#    
#  ),
#  
#  #merge biomass with community
#  tar_target(
#    name = remaining_biomass_merged,
#    command = merge_community_biomass(community, standing_biomass)
#  )
#  
#
#
#  
#
#  
)
#
#