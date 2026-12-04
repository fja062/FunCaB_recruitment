#download_data
download_plan <- list(
  
  # download data
  
  # site information needed for Hargreaves PET
  tar_target(
    name = site_info_raw,
    command = readr::read_csv("data/VCG_site_info.csv")
  ),
  
  # biomass
  tar_target(
    name = removed_biomass_download,
    command =  get_file(node = "4c5v2",
                        file = "FunCaB_clean_biomass_2015-2021.csv",
                        path = "data",
                        remote_path = "1_Biomass_removal"),
    format = "file"
  ),
  
  # community composition
  tar_target(
    name = community_download,
    command =  get_file(node = "4c5v2",
                        file = "FunCaB_clean_composition_2015-2019.csv",
                        path = "data",
                        remote_path = "3_Plant_composition"),
    format = "file"
  ),

  # funcab recruitment composition
  tar_target(
    name = funcab_recruitment_download,
    command =  get_file(node = "4c5v2",
                        file = "FunCaB_raw_recruitment_2018-2019.csv",
                        path = "data",
                        remote_path = "4_Seedling_recruitment"),
    format = "file"
  ),
  

  # downscaled climate data
  tar_target(
    name = gridded_climate_download,
    command = get_file(
      node = "npfa9",
      file = "VCG_clean_gridded_daily_climate_2008-2022.csv",
      path = "data",
      remote_path = "8_Environmental_data"
    ),
    format = "file"
  ),

  # site-level temperature data
    tar_target(
    name = site_temperature_zip,
    command = get_file(
      node = "npfa9",
      file = "VCG_clean_temperature_2009-2022.csv.zip",
      path = "data",
      remote_path = "8_Environmental_data"
    ),
    format = "file"
  ),
  
  tar_target(
    site_temperature_download,
    {
      utils::unzip(site_temperature_zip, exdir = "data")
      "data/VCG_clean_temperature_2009-2022.csv"
    },
    format = "file"
  ),

  # import data
  # biomass
  tar_target(
    name = removed_biomass_raw,
    command =  read_csv(removed_biomass_download)
  ),
  
  # community composition
  tar_target(
    name = community_raw,
    command =  read_csv(community_download)
  ),

    # funcab recruitment
  tar_target(
    name = funcab_recruitment_raw,
    command =  read_csv(funcab_recruitment_download)
  ),
  
    # seedclim recruitment
  tar_target(
    name = seedclim_recruitment_raw,
    command =  read_delim("C:/Users/francesca.jaroszynsk/OneDrive - NINA/nina_projects/FunCaB/data/primary/veg_recruitment/PM_rawdata_1112.csv", delim = ",", col_types = cols(.default = "c"))
  ),

  # climate data
  tar_target(
    name = gridded_climate_raw,
    command =  read_csv(gridded_climate_download)
  ),
  
  # site-level temperature data
  tar_target(
    name = site_temperature_raw,
    command =  read_csv(site_temperature_download)
  )
)

