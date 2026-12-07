# Alkalinity specific targets list for the harmonization step

p3_alk_targets_list <- list(
  
  # Pre-harmonization data prep ---------------------------------------------
  
  # Cleaning steps: 
  # Remove duplicates, ensure meaningful results present, check data status,
  # check media, remove white spaces
  
  # All columns in p3_wqp_data_aoi_* are of class character. Coerce select 
  # columns back to numeric, but first retain original entries in new columns
  # ending in "_original". The default option is to format "ResultMeasureValue"
  # and "DetectionQuantitationLimitMeasure.MeasureValue" to numeric, but 
  # additional variables can be added using the `vars_to_numeric` argument in 
  # format_columns(). By default, format_columns() will retain all columns, but
  # undesired variables can also be dropped from the WQP dataset using the 
  # optional `drop_vars` argument. 
  tar_target(
    name = p3_wqp_data_aoi_formatted_alk,
    command = format_columns(p2_wqp_data_aoi_alk),
    format = "feather"
  ),
  
  # Join in column containing site type info
  tar_target(
    name = p3_wqp_data_aoi_sitetype_alk,
    command = left_join(
      x = p3_wqp_data_aoi_formatted_alk,
      y = p1_wqp_inventory_aoi_alk %>%
        select(OrganizationIdentifier, MonitoringLocationIdentifier,
               ResolvedMonitoringLocationTypeName, CharacteristicName,
               OrganizationFormalName, ProviderName, MonitoringLocationTypeName)
    )
  ),
  
  
  # Pre-harmonization -------------------------------------------------------
  
  # Time and time zone fills
  tar_target(
    name = p3_wqp_data_aoi_date_time_alk,
    command = fill_date_time(dataset = p3_wqp_data_aoi_sitetype_alk,
                             site_data = p2_site_counts_alk),
    packages = c("tidyverse", "lutz", "sf", "sfheaders")
  ),
  
  tar_target(
    name = p3_wqp_data_aoi_ready_alk,
    command = clean_wqp_data(wqp_data = p3_wqp_data_aoi_date_time_alk,
                             char_names_crosswalk = p1_char_names_crosswalk_alk,
                             site_data = p2_site_counts_alk,
                             wqp_metadata = p1_wqp_inventory_aoi_alk),
    packages = c("tidyverse", "feather")
  ),
  
  # Connect cleaned data output to the pipeline
  tar_file_read(
    name = p3_cleaned_wqp_data_alk,
    command = p3_wqp_data_aoi_ready_alk$wqp_data_clean_path,
    read = read_feather(path = !!.x),
    cue = tar_cue("always"),
    packages = "feather"),
  
  
  # Harmonization -----------------------------------------------------------
  
  tar_target(
    name = p3_alk_harmonized,
    command = harmonize_alk(raw_alk = p3_cleaned_wqp_data_alk,
                            p_codes = p3_p_codes),
    packages = c("cli", "tidyverse", "feather", "ggrepel", "scales", "snakecase",
                 "sf", "sfheaders")
  ),
  
  # Record of rows that were dropped early in harmonization for not being part
  # of Alkalinity params of interest
  tar_file_read(
    name = p3_alk_param_change_table,
    command = p3_alk_harmonized$alk_param_change_table_path,
    read = read_csv(file = !!.x)
  ),
  
  tar_file_read(
    name = p3_alk_tiering_record,
    command = p3_alk_harmonized$alk_tiering_record_path,
    read = read_csv(file = !!.x)
  ),
  
  # Harmonized Alkalinity data containing grouping IDs for simultaneous
  # records, but not aggregated
  tar_file_read(
    name = p3_alk_preagg_grouped,
    command = p3_alk_harmonized$alk_grouped_preagg_path,
    read = read_feather(path = !!.x),
    packages = "feather"),
  
  # Harmonized Alkalinity data after simultaneous record aggregation (i.e.,
  # final product)
  tar_file_read(
    name = p3_alk_agg_harmonized,
    command = p3_alk_harmonized$alk_harmonized_path,
    read = read_csv(file = !!.x)),
  
  # Create a copy of the csv in feather format
  tar_file_read(
    name = p3_alk_agg_harmonized_feather,
    command = {
      out_path <- gsub(x = p3_alk_harmonized$alk_harmonized_path,
                       pattern = ".csv",
                       replacement = ".feather")
      
      write_feather(x = p3_alk_agg_harmonized,
                    path = out_path)
      
      out_path
    },
    packages = c("targets", "feather"),
    read = read_feather(path = !!.x)
  ),
  
  # Export
  tar_target(
    name = p3_alk_agg_harmonized_feather_drive_file,
    command = {
      p0_check_alk_drive
      export_single_file(target = p3_alk_agg_harmonized_feather,
                         drive_path = p0_alk_output_path,
                         stable = p0_harmonization_config$alk_use_stable,
                         google_email = p0_harmonization_config$google_email,
                         date_stamp = p0_harmonization_config$alk_stable_date)
    },
    packages = c("tidyverse", "googledrive"),
    error = "stop"
  ),
  
  
  # Site info ---------------------------------------------------------------
  
  # Generate site metadata after harmonization is complete
  tar_file_read(
    name = p3_alk_harmonized_site_info,
    command = {
      # Pull and clean data
      alk_sites <- get_site_info(dataset = p3_alk_preagg_grouped)
      
      out_path <- "3_harmonize/out/alk_harmonized_site_info.feather"
      
      alk_sites %>%
        write_feather(path = out_path)
      
      out_path
    },
    read = read_feather(path = !!.x),
    packages = c("tidyverse", "dataRetrieval", "feather")
  ),
  
  # Export
  tar_target(
    name = p3_alk_site_info_drive_file,
    command = {
      p0_check_alk_drive
      export_single_file(target = p3_alk_harmonized_site_info,
                         drive_path = p0_alk_output_path,
                         stable = p0_harmonization_config$alk_use_stable,
                         google_email = p0_harmonization_config$google_email,
                         date_stamp = p0_harmonization_config$alk_stable_date)
    },
    packages = c("tidyverse", "googledrive"),
    error = "stop"
  ),
  
  # Get file IDs ------------------------------------------------------------
  
  # In order to access "stable" versions of the dataset created by the pipeline,
  # we get their Google Drive file IDs and store those in the repo so that
  # the harmonization pipeline can retrieve them more easily. The targets below
  # will include all file IDs in the Drive location, not just stable ones
  
  tar_file_read(
    name = p3_alk_drive_ids,
    command = get_file_ids(google_email = p0_harmonization_config$google_email,
                           drive_folder = p0_alk_output_path,
                           file_path = "3_harmonize/out/alk_drive_ids.csv",
                           depend = p3_alk_site_info_drive_file
    ),
    read = read_csv(file = !!.x),
    packages = c("tidyverse", "googledrive")
  )
  
)