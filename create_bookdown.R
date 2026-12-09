
bookdown_targets_list <- list(
  
  # Track files -------------------------------------------------------------
  
  tar_file(index, "index.Rmd"),
  
  tar_file(technical_details_rmd,
           "bookdown_raw/01_technical_details.Rmd"),
  
  tar_file(download_rmd,
           "bookdown_raw/02_download.Rmd"),
  
  tar_file(tiering_overview_rmd,
           "bookdown_raw/03_tiering_overview.Rmd"),

  # tar_file(chla_harmonization_rmd,
  #          "bookdown_raw/04_chla_harmonization.Rmd"),
  # 
  # tar_file(doc_harmonization_rmd,
  #          "bookdown_raw/05_doc_harmonization.Rmd"),
  # 
  # tar_file(sdd_harmonization_rmd,
  #          "bookdown_raw/06_sdd_harmonization.Rmd"),
  # 
  # tar_file(tss_harmonization_rmd,
  #          "bookdown_raw/07_tss_harmonization.Rmd"),
  # 
  # tar_file(cdom_harmonization_rmd,
  #          "bookdown_raw/08_cdom_harmonization.Rmd"),
  
  tar_file(wc_harmonization_rmd,
           "bookdown_raw/09_wc_harmonization.Rmd"),
  
  tar_file(alk_harmonization_rmd,
           "bookdown_raw/10_alk_harmonization.Rmd"),
  
  tar_file(notes_rmd,
           "bookdown_raw/notes.Rmd"),
  
  tar_file(references_rmd,
           "bookdown_raw/references.Rmd"),
  
  
  # Knit chapters -----------------------------------------------------------
  
  tar_target(
    technical_details,
    render(
      technical_details_rmd,
      output_file = "01_technical_details",
      output_dir = "chapters") %>%
      change_ext(inext = "md", outext = "Rmd"),
    format = "file",
    cue = tar_cue("always"),
    packages = "rmarkdown"
  ),
  
  tar_target(
    download_report,
    render(
      download_rmd,
      params = list(
        site_counts = bind_rows(
          # p2_site_counts_chl,
          # p2_site_counts_doc,
          # p2_site_counts_sdd,
          # p2_site_counts_tss,
          # p2_site_counts_cdom,
          # p2_site_counts_wc,
          p2_site_counts_alk
        ),
        global_grid = p1_global_grid,
        yaml_contents = list(
          # chlorophyll = p1_wqp_params_chl$chlorophyll,
          # doc = p1_wqp_params_doc$doc,
          # sdd = p1_wqp_params_sdd$sdd,
          # tss = p1_wqp_params_tss$tss,
          # cdom = p1_wqp_params_cdom$cdom,
          # wc = p1_wqp_params_wc$water_color,
          alk = p1_wqp_params_alk$alkalinity
        )),
      output_file = "02_download",
      output_dir = "chapters") %>%
      change_ext(inext = "md", outext = "Rmd"),
    format = "file",
    packages = c("tidyverse", "sf", "tigris", "kableExtra", "rmarkdown")
  ),
  
  tar_target(
    tiering_overview,
    render(
      tiering_overview_rmd,
      output_file = "03_tiering_overview",
      output_dir = "chapters") %>%
      change_ext(inext = "md", outext = "Rmd"),
    format = "file",
    packages = c("tidyverse", "bookdown", "rmarkdown")
  ),
  
  # tar_target(
  #   chla_harmonization_report,
  #   render(
  #     chla_harmonization_rmd,
  #     params = list(
  #       documented_drops = p3_documented_drops,
  #       chla_chars = p1_wqp_params_chl$chlorophyll),
  #     output_file = "04_chla_harmonization",
  #     output_dir = "chapters") %>%
  #     change_ext(inext = "md", outext = "Rmd"),
  #   format = "file",
  #   packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
  #                "rmarkdown")
  # ),
  # 
  # tar_target(
  #   doc_harmonization_report,
  #   render(
  #     doc_harmonization_rmd,
  #     params = list(
  #       documented_drops = p3_documented_drops,
  #       doc_chars = p1_wqp_params_doc$doc),
  #     output_file = "05_doc_harmonization",
  #     output_dir = "chapters") %>%
  #     change_ext(inext = "md", outext = "Rmd"),
  #   format = "file",
  #   packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
  #                "rmarkdown")
  # ),
  # 
  # tar_target(
  #   sdd_harmonization_report,
  #   render(
  #     sdd_harmonization_rmd,
  #     params = list(
  #       documented_drops = p3_documented_drops,
  #       sdd_chars = p1_wqp_params_sdd$sdd),
  #     output_file = "06_sdd_harmonization",
  #     output_dir = "chapters") %>%
  #     change_ext(inext = "md", outext = "Rmd"),
  #   format = "file",
  #   packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
  #                "rmarkdown")
  # ),
  # 
  # tar_target(
  #   tss_harmonization_report,
  #   render(
  #     tss_harmonization_rmd,
  #     params = list(
  #       documented_drops = p3_documented_drops,
  #       tss_chars = p1_wqp_params_tss$tss),
  #     output_file = "07_tss_harmonization",
  #     output_dir = "chapters") %>%
  #     change_ext(inext = "md", outext = "Rmd"),
  #   format = "file",
  #   packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
  #                "rmarkdown")
  # ),
  # 
  # tar_target(
  #   cdom_harmonization_report,
  #   render(
  #     cdom_harmonization_rmd,
  #     params = list(
  #       documented_drops = p3_documented_drops,
  #       cdom_chars = p1_wqp_params_cdom$cdom,
  #       tiering_record = p3_cdom_tiering_record,
  #       param_drop_record = p3_cdom_param_drop_record),
  #     output_file = "08_cdom_harmonization",
  #     output_dir = "chapters") %>%
  #     change_ext(inext = "md", outext = "Rmd"),
  #   format = "file",
  #   packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
  #                "rmarkdown", "scales")
  # ),
  
  # tar_target(
  #   wc_harmonization_report,
  #   render(
  #     wc_harmonization_rmd,
  #     params = list(
  #       documented_drops = p3_documented_drops,
  #       wc_chars = p1_wqp_params_wc$water_color,
  #       tiering_record = p3_wc_tiering_record,
  #       param_change_table = p3_wc_param_change_table),
  #     output_file = "09_wc_harmonization",
  #     output_dir = "chapters") %>%
  #     change_ext(inext = "md", outext = "Rmd"),
  #   format = "file",
  #   packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
  #                "rmarkdown", "scales")
  # ),
  
  tar_target(
    alk_harmonization_report,
    render(
      alk_harmonization_rmd,
      params = list(
        documented_drops = p3_documented_drops,
        alk_chars = p1_wqp_params_alk$alkalinity,
        tiering_record = p3_alk_tiering_record,
        param_change_table = p3_alk_param_change_table),
      output_file = "10_alk_harmonization",
      output_dir = "chapters") %>%
      change_ext(inext = "md", outext = "Rmd"),
    format = "file",
    packages = c("tidyverse", "bookdown", "ggrepel", "viridis", "kableExtra",
                 "rmarkdown", "scales")
  ),
  
  tar_target(
    notes,
    render(
      notes_rmd,
      output_file = "notes",
      output_dir = "chapters") %>%
      change_ext(inext = "md", outext = "Rmd"),
    format = "file",
    packages = c("bookdown", "rmarkdown", "tidyverse")
  ),
  
  tar_target(
    references,
    render(
      references_rmd,
      output_file = "references",
      output_dir = "chapters") %>%
      change_ext(inext = "md", outext = "Rmd"),
    format = "file",
    packages = c("bookdown", "rmarkdown", "tidyverse")
  ),
  
  # Render book -------------------------------------------------------------
  
  tar_target(
    book,
    render_with_deps(index = index,
                     deps = c(technical_details,
                              download_report,
                              tiering_overview,
                              # chla_harmonization_report,
                              # doc_harmonization_report,
                              # sdd_harmonization_report,
                              # tss_harmonization_report,
                              # cdom_harmonization_report,
                              wc_harmonization_report,
                              notes,
                              references)),
    cue = tar_cue("always")
  )
  
  
)