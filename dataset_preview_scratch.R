library(targets)
library(tidyverse)

alk <- tar_read(p3_cleaned_wqp_data_alk)

# Basic methods x unit summary
methods_summary <- alk %>%
  count(
    CharacteristicName, 
    USGSPCode,
    ResultSampleFractionText,
    ResultAnalyticalMethod.MethodName,
    ResultMeasure.MeasureUnitCode
  ) %>%
  arrange(desc(n))

methods_summary %>%
  View()

write_csv(
  x = methods_summary,
  file = "alkalinity_charname_pcode_fraction_methods_units_summary.csv"
)

# More detailed summary based on Kerri's colleague's input:
alk_flagged <- alk %>%
  mutate(
    # A flag that indicates when something potentially noteworthy with regards
    # to sample reliability was found in the record
    reliability_flag = case_when(
      
      # Headspace mentioned
      if_any(all_of(c("ResultCommentText", "ActivityCommentText")),
             ~grepl(pattern = "headspace|head space", x = coalesce(.x, ""),
                    ignore.case = TRUE)
      ) ~ "Headspace mentioned",
      
      # Glass bottle mentioned (doesn't guarantee it's about alkalinity sample though)
      grepl(pattern = "amber glass|amber bottle|glass bottle", x = ActivityCommentText,
            ignore.case = TRUE) |
        grepl(pattern = "glass", x = SampleCollectionEquipmentName,
              ignore.case = TRUE)~ "Glass or amber bottle mentioned",
      
      # Plastic bottle mentioned 
      if_any(all_of(c("SampleCollectionEquipmentName",
                      "SampleCollectionMethod.MethodIdentifier",
                      "SampleCollectionMethod.MethodName")),
             ~grepl(pattern = "plastic", x = coalesce(.x, ""),
                    ignore.case = TRUE)
      ) ~ "Plastic bottle mentioned",
      
      # Both glass and plastic mentioned...
      grepl(pattern = "plastic", x = ActivityCommentText,
            ignore.case = TRUE) &
        grepl(pattern = "glass", x = ActivityCommentText,
              ignore.case = TRUE) ~ "Both glass and plastic mentioned",
      
      # Ice or cold storage mentioned (seemingly in the affirmative). "fridge"
      # as a regex didn't yield results that were reliable so not included
      if_any(
        all_of(c("ResultCommentText", "ActivityCommentText")),
        ~ grepl(pattern = "RECEIVED ON ICE", x = coalesce(.x, ""), ignore.case = TRUE) |
          (
            grepl(pattern = "\\brefrig", x = coalesce(.x, ""), ignore.case = TRUE) &
              !grepl(pattern = "\\b(?:no|not)\\s+refrig", x = coalesce(.x, ""), ignore.case = TRUE)
          )
      ) ~ "Received on ice or seems to be stored cold",
      
      # Indications that samples not received cold or not stored cold
      if_any(all_of(c("ResultCommentText", "ActivityCommentText")),
             ~grepl(pattern = paste0(c("recvd warm", "recd warm", "rec warm",
                                       "arrived warm", "arrived very warm",
                                       "No ice in cooler", "No ice left"),
                                     collapse = "|"), x = coalesce(.x, ""),
                    ignore.case = TRUE)
      ) ~ "Maybe have been received or stored warm",
      
      # Mentions HgCl2
      grepl(pattern = "HgCl2", x = ActivityCommentText,
            ignore.case = TRUE) ~ "Mentions HgCl2",
      
      .default = NA_character_
    )
  )


alk_flagged %>%
  count(reliability_flag) %>%
  arrange(desc(n)) %>%
  View()


flag_summary <- alk_flagged %>%
  count(
    CharacteristicName, 
    USGSPCode,
    ResultSampleFractionText,
    ResultAnalyticalMethod.MethodName,
    ResultMeasure.MeasureUnitCode,
    reliability_flag
  ) %>%
  arrange(desc(n))

write_csv(
  x = flag_summary,
  file = "alkalinity_charname_pcode_fraction_methods_units_flag_summary.csv"
)












# Precursor work ----------------------------------------------------------

alk %>%
  count(
    CharacteristicName, 
    USGSPCode,
    ResultAnalyticalMethod.MethodName,
    ResultMeasure.MeasureUnitCode
  ) %>%
  View()

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("headspace", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "headspace", x = ResultCommentText, ignore.case = TRUE)) %>%
  count(ResultCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("fixed", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "fixed", x = ResultCommentText, ignore.case = TRUE)) %>%
  count(ResultCommentText)


alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("plastic", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "plastic", x = SampleCollectionMethod.MethodName, ignore.case = TRUE)) %>%
  count(SampleCollectionMethod.MethodName)


alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("silicate", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "silicate", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)


alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("amber", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "amber", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("glass", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "glass", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)


alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("HgCl2", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "HgCl2", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("mercury", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "mercury", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("preservative", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "preservative", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("chloride", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "chloride", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("ampule", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "ampule", x = ResultCommentText, ignore.case = TRUE)) %>%
  count(ResultCommentText)


alk %>%
  count(ResultSampleFractionText) %>%
  arrange(desc(n))

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("refrig", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "refrig", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText) %>%
  arrange(desc(n))

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("fridge", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "fridge", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText) %>%
  arrange(desc(n))

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("chill", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "chill", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("cooler", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "cooler", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText)

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("on ice", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "on ice", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText) %>%
  arrange(desc(n))

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("no ice", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "no ice", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText) %>%
  arrange(desc(n))

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("arrived very warm", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))

alk %>%
  filter(grepl(pattern = "warm", x = ActivityCommentText, ignore.case = TRUE)) %>%
  count(ActivityCommentText) %>%
  arrange(desc(n))

"RECEIVED ON ICE|\\brefrig"&
  !grepl("\\b(?:no|not)\\s+refrig", x, ignore.case = TRUE)

"recvd warm|recd warm|rec warm|arrived warm|arrived very warm|No ice in cooler|No ice left"

"received cracked|cap cracked|bottle cracked|recvd cracked|recvd frozen and cracked|cracked cap|cap was cracked|cracked btl|bottle was cracked|cracked lid|bottle [0-9]{1,2} cracked"

alk %>%
  summarise(
    across(everything(),
           ~sum(str_count(as.character(.),
                          regex("NaOH", ignore_case = TRUE)
           ), na.rm = TRUE
           )
    )
  ) %>%
  pivot_longer(cols = everything()) %>%
  arrange(desc(value))



