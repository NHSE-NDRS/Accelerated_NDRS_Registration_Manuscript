# This script contains the functions required for the accelerated NDRS cancer registration manuscript

#' Function to calculate percentage concordance and discordance for the following fields between 
#' registrations in two datasets, joined by TUMOURID: 
#' 
#' * Invasive cancer (defined as any cancer with a behaviour code of 3, 5, 6 or 9, excluding skin 
#' BCC and SCC ICD10 C44 ICDO 8050-8098)
#' * Stage III, and IV diagnosis (defined as a cancer with stage 3 or 4 recorded in the following 
#' staging systems: TNM, FIGO, Ann Arbor, R-ISS or ENETS)
#' * SITE_CODED
#' * MORPH_CODED
#' * BEHAVIOUR_CODED
#' * STAGE_BEST
#
#' @param earlier_data First comparison dataset
#' @param later_data Second comparison dataset
#' @param concordance_type Extract percentage concordance or the reason for non-matching data
#' @param level Extract either percentages for registrations not in each dataset and reason for this
#' , total concordance/discordance or concordance/discordance by registration event type
#' @return dataframe or list of dataframes for level = joining
#' @examples
#' dataset_joining <- calculate_concordance(earlier_data, later_data, level = "joining")
#' total_concordance <- calculate_concordance(earlier_data, later_data, concordance_type = "concordance", level = "overall")
#' event_type_concordance <- calculate_concordance(earlier_data, later_data, concordance_type = "concordance", level = "event_type")
#' total_discordance <- calculate_concordance(earlier_data, later_data, concordance_type = "discordance_reason", level = "overall")
#' event_type_discordance <- calculate_concordance(earlier_data, later_data, concordance_type = "discordance_reason", level = "event_type")

calculate_concordance <- function(earlier_data,
                                  later_data,
                                  concordance_type = "concordance", # concordance or discordance_reason
                                  level = "overall" # joining, overall or event_type
                                  ) {
  
  # Merge earlier and later data together on "CLINICALTRIALID" and "TUMOURID"
  # Keeping registrations that don't exist in either extract
  
  comparison_data <- merge(earlier_data,
                           later_data,
                           by = c("CLINICALTRIALID", "TUMOURID"),
                           all = TRUE,
                           suffixes = c("_earlier", "_later")
                           )
  
  # For level == "joining"
  # Calculate percentage of registrations that do not join in the datasets, and reason for this
  if (level == "joining") {
    
    # Registrations not in the earlier data
    not_in_earlier <- comparison_data |>
      filter(is.na(SNAPSHOT_earlier))
    
    # Registrations not in the later data
    not_in_later <- comparison_data |>
      filter(is.na(SNAPSHOT_later))

    # Find reason for registrations not existing in the dataset
    # Is the record in the dataset at all?
    # If so, does it have a date after July 2023 or has the morph/site changed?
    
    # For registrations not in earlier dataset
    not_in_earlier_reason <- ncrd_data |> #Using original data (should update this to a user param)
      filter(SNAPSHOT == unique(earlier_data$SNAPSHOT)) |>
      merge(not_in_earlier,
            by = c("TUMOURID", 
                   "CLINICALTRIALID"),
            all.y = TRUE
            ) |>
      mutate(`Reason for not joining` = case_when(
        is.na(TUMOURID_PSEUDOID) ~ "Did not exist in comparison snapshot",
        DIAGNOSISDATE > as.Date("2023-07-31", "%Y-%m-%d") ~ "Diagnosis date after July 2023",
        !BEHAVIOUR_CODED %in% c(3, 5, 6, 9) ~ "Behaviour code change",
        ((substr(SITE_CODED, 1, 3) %in% c("C44") | SITE_CODED %in% c("C000", "C001", "C002")) &
          MORPH_CODED %in% c(8051:8081, 8083:8098)) ~ "Site code change",
        TRUE ~ "Other"
        )) |>
      group_by(`Reason for not joining`) |>
      summarise(`Number for reason not in earlier` = n()) |>
      mutate(
        `Total not in earlier` = n_distinct(not_in_earlier$TUMOURID),
        `Percentage total not in earlier` = sprintf("%.1f", 
                                                    round(nrow(not_in_earlier) / 
                                                            nrow(comparison_data) * 100,
                                                          1)),
        `Percentage for reason not in earlier` = sprintf("%.1f", 
                                                         round(`Number for reason not in earlier` / 
                                                                 n_distinct(not_in_earlier$TUMOURID) * 100, 
                                                               1))
      )

    # For registrations not in later dataset
    not_in_later_reason <- ncrd_data |>
      filter(SNAPSHOT == unique(later_data$SNAPSHOT)) |>
      merge(not_in_later,
            by = c("TUMOURID", "CLINICALTRIALID"),
            all.y = TRUE
            ) |>
      mutate(`Reason for not joining` = case_when(
        is.na(TUMOURID_PSEUDOID) ~ "Did not exist in comparison snapshot",
        DIAGNOSISDATE > as.Date("2023-07-31", "%Y-%m-%d") ~ "Diagnosis date after July 2023",
        !BEHAVIOUR_CODED %in% c(3, 5, 6, 9) ~ "Behaviour code change",
        ((substr(SITE_CODED, 1, 3) %in% c("C44") | SITE_CODED %in% c("C000", "C001", "C002")) &
          MORPH_CODED %in% c(8051:8081, 8083:8098)) ~ "Site code change",
        TRUE ~ "Other"
        )) |>
      group_by(`Reason for not joining`) |>
      summarise(`Number for reason not in later` = n()) |>
      mutate(
        `Total not in later` = n_distinct(not_in_later$TUMOURID),
        `Percentage total not in later` = sprintf("%.1f", 
                                                  round(nrow(not_in_later) / 
                                                          nrow(comparison_data) * 100, 
                                                        1)),
        `Percentage for reason not in later` = sprintf("%.1f", 
                                                       round(`Number for reason not in later` / 
                                                               n_distinct(not_in_later$TUMOURID) * 100, 
                                                             1))
      )

    return(list(
      not_in_earlier_reason = not_in_earlier_reason,
      not_in_later_reason = not_in_later_reason
    ))
  }
  
  ## For each variable, assess if the data matches exactly in both datasets
  ## If data does not match, assign reason for this as either: 
  ## registration not in earlier or not in later;
  ## value differs between datasets;
  ## value exists in one of the datasets but not the other (for invasive cancer and stage III/IV)
  
  # INVASIVE_CANCER
  ## Defined as any cancer with a behavior code of 3, 6, 5 or 9
  comparison_data <- comparison_data |>
    mutate(INVASIVE_CANCER_match = case_when(
      
      (BEHAVIOUR_CODED_earlier %in% c("3", "5", "6", "9") &
        BEHAVIOUR_CODED_later %in% c("3", "5", "6", "9")) ~ "Match",

      (BEHAVIOUR_CODED_earlier %in% c("3", "5", "6", "9") &
        !(BEHAVIOUR_CODED_later %in% c("3", "5", "6", "9"))) ~ "Not in later",

      (!(BEHAVIOUR_CODED_earlier %in% c("3", "5", "6", "9")) &
        BEHAVIOUR_CODED_later %in% c("3", "5", "6", "9")) ~ "Not in earlier",

      TRUE ~ "Not in either"
    ))

  ## Detail for reason data does not match
  comparison_data <- comparison_data |>
    mutate(INVASIVE_CANCER_detail = case_when(
      INVASIVE_CANCER_match == "Match" ~ "Match",
      INVASIVE_CANCER_match == "Not in either" ~ "Not in either",
      is.na(SNAPSHOT_later) ~ "Registration not in later",
      is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      TRUE ~ "Value differs"
    ))

  # Stage III and IV diagnosis 
  ## Defined as any cancer with TNM, FIGO, Ann Arbor, ISS, ENETS stage III or IV

  ## Stage IV
  comparison_data <- comparison_data |>
    mutate(
      STAGE_IV_earlier = case_when(
        (STAGE_BEST_SYSTEM_earlier %in% c(
          "AnnArbor",
          "FIGO",
          "ISS",
          "UICC 8",
          "ENETS 2007"
        ) &
          substr(STAGE_BEST_earlier, 1, 1) == "4") ~ "y",
        TRUE ~ "n"
      ),
      STAGE_IV_later = case_when(
        (STAGE_BEST_SYSTEM_later %in% c(
          "AnnArbor",
          "FIGO",
          "ISS",
          "UICC 8",
          "ENETS 2007"
        ) &
          substr(STAGE_BEST_later, 1, 1) == "4") ~ "y",
        TRUE ~ "n"
      )
    ) |>
    mutate(STAGE_IV_match = case_when(
      STAGE_IV_earlier == "y" & STAGE_IV_later == "y" ~ "Match",
      STAGE_IV_earlier == "y" & STAGE_IV_later == "n" ~ "Not in later",
      STAGE_IV_earlier == "n" & STAGE_IV_later == "y" ~ "Not in earlier",
      TRUE ~ "Not in either"
    ))

  ## Stage III
  comparison_data <- comparison_data |>
    mutate(
      STAGE_III_earlier = case_when(
        (STAGE_BEST_SYSTEM_earlier %in% c(
          "AnnArbor",
          "FIGO",
          "ISS",
          "UICC 8",
          "ENETS 2007"
        ) &
          substr(STAGE_BEST_earlier, 1, 1) == "3") ~ "y",
        TRUE ~ "n"
      ),
      STAGE_III_later = case_when(
        (STAGE_BEST_SYSTEM_later %in% c(
          "AnnArbor",
          "FIGO",
          "ISS",
          "UICC 8",
          "ENETS 2007"
        ) &
          substr(STAGE_BEST_later, 1, 1) == "3") ~ "y",
        TRUE ~ "n"
      )
    ) |>
    mutate(STAGE_III_match = case_when(
      STAGE_III_earlier == "y" & STAGE_III_later == "y" ~ "Match",
      STAGE_III_earlier == "y" & STAGE_III_later == "n" ~ "Not in later",
      STAGE_III_earlier == "n" & STAGE_III_later == "y" ~ "Not in earlier",
      TRUE ~ "Not in either"
    ))

  ## Stage III or IV
  comparison_data <- comparison_data |>
    mutate(
      STAGE_III_IV_earlier = case_when(
        (STAGE_BEST_SYSTEM_earlier %in% c(
          "AnnArbor",
          "FIGO",
          "ISS",
          "UICC 8",
          "ENETS 2007"
        ) &
          substr(STAGE_BEST_earlier, 1, 1) %in% c("3", "4")) ~ "y",
        TRUE ~ "n"
      ),
      STAGE_III_IV_later = case_when(
        (STAGE_BEST_SYSTEM_later %in% c(
          "AnnArbor",
          "FIGO",
          "ISS",
          "UICC 8",
          "ENETS 2007"
        ) &
          substr(STAGE_BEST_later, 1, 1) %in% c("3", "4")) ~ "y",
        TRUE ~ "n"
      )
    ) |>
    mutate(STAGE_III_IV_match = case_when(
      STAGE_III_IV_earlier == "y" & STAGE_III_IV_later == "y" ~ "Match",
      STAGE_III_IV_earlier == "y" & STAGE_III_IV_later == "n" ~ "Not in later",
      STAGE_III_IV_earlier == "n" & STAGE_III_IV_later == "y" ~ "Not in earlier",
      TRUE ~ "Not in either"
    ))

  ## Detail for reason data does not match for stage IV
  comparison_data <- comparison_data |>
    mutate(STAGE_IV_detail = case_when(
      STAGE_IV_match == "Match" ~ "Match",
      STAGE_IV_match == "Not in either" ~ "Not in either",
      STAGE_IV_match == "Not in later" & is.na(SNAPSHOT_later) ~ "Registration not in later",
      STAGE_IV_match == "Not in earlier" & is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      STAGE_IV_match == "Not in later" & !is.na(SNAPSHOT_later) ~ "Value only exists in earlier",
      STAGE_IV_match == "Not in earlier" & !is.na(SNAPSHOT_earlier) ~ "Value only exists in later",
      TRUE ~ "Value differs"
    ))
  
  ## Detail for reason data does not match for stage III
  comparison_data <- comparison_data |>
    mutate(STAGE_III_detail = case_when(
      STAGE_III_match == "Match" ~ "Match",
      STAGE_III_match == "Not in either" ~ "Not in either",
      STAGE_III_match == "Not in later" & is.na(SNAPSHOT_later) ~ "Registration not in later",
      STAGE_III_match == "Not in earlier" & is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      STAGE_III_match == "Not in later" & !is.na(SNAPSHOT_later) ~ "Value only exists in earlier", 
      STAGE_III_match == "Not in earlier" & !is.na(SNAPSHOT_earlier) ~ "Value only exists in later", 
      TRUE ~ "Value differs"
    ))

  ## Detail for reason data does not match for stage III/IV
  comparison_data <- comparison_data |>
    mutate(STAGE_III_IV_detail = case_when(
      STAGE_III_IV_match == "Match" ~ "Match",
      STAGE_III_IV_match == "Not in either" ~ "Not in either",
      STAGE_III_IV_match == "Not in later" & is.na(SNAPSHOT_later) ~ "Registration not in later",
      STAGE_III_IV_match == "Not in earlier" & is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      STAGE_III_IV_match == "Not in later" & !is.na(SNAPSHOT_later) ~ "Value only exists in earlier", 
      STAGE_III_IV_match == "Not in earlier" & !is.na(SNAPSHOT_earlier) ~ "Value only exists in later",
      TRUE ~ "Value differs"
    ))

  # SITE_CODED
  comparison_data <- comparison_data |>
    mutate(SITE_CODED_match = case_when(
      SITE_CODED_earlier == SITE_CODED_later ~ "Match",
      TRUE ~ "No match"
    ))

  ## Detail for reason data does not match for SITE_CODED
  comparison_data <- comparison_data |>
    mutate(SITE_CODED_detail = case_when(
      SITE_CODED_earlier == SITE_CODED_later ~ "Match", 
      is.na(SNAPSHOT_later) ~ "Registration not in later",
      is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      TRUE ~ "Value differs"
      ))

  # MORPH_CODED
  comparison_data <- comparison_data |>
    mutate(MORPH_CODED_match = case_when(
      MORPH_CODED_earlier == MORPH_CODED_later ~ "Match",
      TRUE ~ "No match"
    ))
  
  ## Detail for reason data does not match for MORPH_CODED
  comparison_data <- comparison_data |>
    mutate(MORPH_CODED_detail = case_when(
      MORPH_CODED_earlier == MORPH_CODED_later ~ "Match", 
      is.na(SNAPSHOT_later) ~ "Registration not in later",
      is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      TRUE ~ "Value differs"
    ))

  # BEHAVIOUR_CODED
  comparison_data <- comparison_data |>
    mutate(BEHAVIOUR_CODED_match = case_when(
      BEHAVIOUR_CODED_earlier == BEHAVIOUR_CODED_later ~ "Match",
      TRUE ~ "No match"
    ))

  ## Detail for reason data does not match for BEHAVIOUR_CODED
  comparison_data <- comparison_data |>
    mutate(BEHAVIOUR_CODED_detail = case_when(
      BEHAVIOUR_CODED_earlier == BEHAVIOUR_CODED_later ~ "Match", 
      is.na(SNAPSHOT_later) ~ "Registration not in later",
      is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      TRUE ~ "Value differs"
    ))

  # STAGE_BEST
  comparison_data <- comparison_data |>
    mutate(STAGE_BEST_match = case_when(
      STAGE_BEST_earlier == STAGE_BEST_later ~ "Match",
      TRUE ~ "No match"
    ))

  ## Detail for reason data does not match for STAGE_BEST
  comparison_data <- comparison_data |>
    mutate(STAGE_BEST_detail = case_when(
      STAGE_BEST_earlier == STAGE_BEST_later ~ "Match", 
      is.na(SNAPSHOT_later) ~ "Registration not in later",
      is.na(SNAPSHOT_earlier) ~ "Registration not in earlier",
      TRUE ~ "Value differs"
    ))

  
  # For concordance_type = "concordance" and level = "overall"
  if (concordance_type == "concordance") {
    
    if (level == "overall") {
      
      # INVASIVE_CANCER_match
      INVASIVE_CANCER_match <- comparison_data |>
        group_by(MATCH = INVASIVE_CANCER_match) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either") |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        mutate(variable = "INVASIVE_CANCER")

      # stage III/Iv match
      STAGE_IV_match <- comparison_data |>
        group_by(MATCH = STAGE_IV_match) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either") |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        mutate(variable = "STAGE_IV")

      STAGE_III_match <- comparison_data |>
        group_by(MATCH = STAGE_III_match) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either") |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        mutate(variable = "STAGE_III")

      STAGE_III_IV_match <- comparison_data |>
        group_by(MATCH = STAGE_III_IV_match) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either") |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        mutate(variable = "STAGE_III or IV")

      # SITE_CODED
      SITE_CODED_match <- comparison_data |>
        group_by(MATCH = SITE_CODED_match) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / nrow(comparison_data)) * 100, 1)) |>
        mutate(variable = "SITE_CODED")

      # MORPH_CODED
      MORPH_CODED_match <- comparison_data |>
        group_by(MATCH = MORPH_CODED_match) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / nrow(comparison_data)) * 100, 1)) |>
        mutate(variable = "MORPH_CODED")

      # BEHAVIOUR_CODED
      BEHAVIOUR_CODED_match <- comparison_data |>
        group_by(MATCH = BEHAVIOUR_CODED_match) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / nrow(comparison_data)) * 100, 1)) |>
        mutate(variable = "BEHAVIOUR_CODED")

      # STAGE_BEST
      STAGE_BEST_match <- comparison_data |>
        group_by(MATCH = STAGE_BEST_match) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / nrow(comparison_data)) * 100, 1)) |>
        mutate(variable = "STAGE_BEST")
    }

    # For concordance_type = "concordance" and level = "event_type"
    if (level == "event_type") {
      
      # Calculate concordance for each variable by event type between datasets
      
      # denom = total cases by that event transition
      # denom for invasive cancer or stage III/IV concordance needs to be total cases in either 
      # snapshot that are invasive cancer or stage III/IV
      
      ## INVASIVE_CANCER

      ### denom by event transition for invasive cancer
      concordance_denom_inv <- comparison_data |>
        filter(!INVASIVE_CANCER_match == "Not in either") |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(denom = n())

      ### INVASIVE_CANCER_match
      INVASIVE_CANCER_match <- comparison_data |>
        group_by(MATCH = INVASIVE_CANCER_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either")

      ### merge and calculate %
      INVASIVE_CANCER_match <- merge(INVASIVE_CANCER_match, 
                                     concordance_denom_inv,
                                     by = c("EVENT_TYPE_earlier", 
                                            "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "INVASIVE_CANCER")

      ## Stage IV
      
      ### denom by event transition for stage Iv
      concordance_denom_stageIV <- comparison_data |>
        filter(!STAGE_IV_match == "Not in either") |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(denom = n())

      ### stage IV match 
      STAGE_IV_match <- comparison_data |>
        group_by(MATCH = STAGE_IV_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either")

      ### merge and calculate %
      STAGE_IV_match <- merge(STAGE_IV_match, 
                              concordance_denom_stageIV,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "STAGE_IV")

      ## Stage III
      
      ### denom by event transition for stage III
      concordance_denom_stageIII <- comparison_data |>
        filter(!STAGE_III_match == "Not in either") |>
        group_by(EVENT_TYPE_earlier, EVENT_TYPE_later) |>
        summarise(denom = n())

      ### stage III match
      STAGE_III_match <- comparison_data |>
        group_by(MATCH = STAGE_III_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either")

      ### merge and calculate %
      STAGE_III_match <- merge(STAGE_III_match, 
                               concordance_denom_stageIII,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "STAGE_III")

      ## Stage III or IV
      
      ### denom by event transition for stage III or IV
      concordance_denom_stageIII_IV <- comparison_data |>
        filter(!STAGE_III_IV_match == "Not in either") |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(denom = n())

      ### stage III or IV match
      STAGE_III_IV_match <- comparison_data |>
        group_by(MATCH = STAGE_III_IV_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        filter(!MATCH == "Not in either")

      ### merge and calculate %
      STAGE_III_IV_match <- merge(STAGE_III_IV_match, 
                                  concordance_denom_stageIII_IV,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "STAGE_III or IV")

      ## Remaining variables have same denom:
      concordance_denom2 <- comparison_data |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(denom = n())

      ## SITE_CODED
      SITE_CODED_match <- comparison_data |>
        group_by(MATCH = SITE_CODED_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n())

      #### merge and calculate %
      SITE_CODED_match <- merge(SITE_CODED_match, 
                                concordance_denom2,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "SITE_CODED")

      ## MORPH_CODED
      MORPH_CODED_match <- comparison_data |>
        group_by(MATCH = MORPH_CODED_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n())

      ### merge and calculate %
      MORPH_CODED_match <- merge(MORPH_CODED_match, 
                                 concordance_denom2,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "MORPH_CODED")


      ## BEHAVIOUR_CODED
      BEHAVIOUR_CODED_match <- comparison_data |>
        group_by(MATCH = BEHAVIOUR_CODED_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n())

      ### merge and calculate %
      BEHAVIOUR_CODED_match <- merge(BEHAVIOUR_CODED_match, 
                                     concordance_denom2,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "BEHAVIOUR_CODED")

      ## STAGE_BEST
      STAGE_BEST_match <- comparison_data |>
        group_by(MATCH = STAGE_BEST_match, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n())

      ### merge and calculate %
      STAGE_BEST_match <- merge(STAGE_BEST_match, 
                                concordance_denom2,
        by = c("EVENT_TYPE_earlier", 
               "EVENT_TYPE_later")) |>
        mutate(concordance = round((n / denom) * 100, 1)) |>
        mutate(variable = "STAGE_BEST")
    }

    # merge concordance together for all variables
    total_concordance <- rbind(
      INVASIVE_CANCER_match,
      STAGE_IV_match,
      STAGE_III_match,
      STAGE_III_IV_match,
      SITE_CODED_match,
      MORPH_CODED_match,
      BEHAVIOUR_CODED_match,
      STAGE_BEST_match
    )

    # filter to matching only (concordance)
    total_concordance <- filter(total_concordance, MATCH == "Match") |>
      mutate(variable = gsub("_", "\n", variable))
    
    # order variables
    total_concordance$variable <- factor(total_concordance$variable,
      levels = c(
        "INVASIVE\nCANCER",
        "STAGE\nIII",
        "STAGE\nIV",
        "STAGE\nIII or IV",
        "SITE\nCODED",
        "MORPH\nCODED",
        "BEHAVIOUR\nCODED",
        "STAGE\nBEST"
      )
    )
  }

  # For concordance_type = "discordance_reason" and level = "overall"
  # calculate % for reason for discordance out of total
  if (concordance_type == "discordance_reason") {
    
    if (level == "overall") {
      
      # INVASIVE_CANCER
      INVASIVE_CANCER_match <- comparison_data |>
        filter(!INVASIVE_CANCER_detail == "Not in either") |>
        group_by(detail = INVASIVE_CANCER_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "INVASIVE_CANCER")

      # Stage IV
      STAGE_IV_match <- comparison_data |>
        filter(!STAGE_IV_detail == "Not in either") |>
        group_by(detail = STAGE_IV_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_IV")

      # Stage III
      STAGE_III_match <- comparison_data |>
        filter(!STAGE_III_detail == "Not in either") |>
        group_by(detail = STAGE_III_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_III")

      # Stage III or IV
      STAGE_III_IV_match <- comparison_data |>
        filter(!STAGE_III_IV_detail == "Not in either") |>
        group_by(detail = STAGE_III_IV_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_III or IV")

      # SITE_CODED
      SITE_CODED_match <- comparison_data |>
        group_by(detail = SITE_CODED_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "SITE_CODED")

      # MORPH_CODED
      MORPH_CODED_match <- comparison_data |>
        group_by(detail = MORPH_CODED_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "MORPH_CODED")

      # BEHAVIOUR_CODED
      BEHAVIOUR_CODED_match <- comparison_data |>
        group_by(detail = BEHAVIOUR_CODED_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "BEHAVIOUR_CODED")

      # STAGE_BEST
      STAGE_BEST_match <- comparison_data |>
        group_by(detail = STAGE_BEST_detail) |>
        summarise(n = n()) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_BEST")
    }

    # For concordance_type = "discordance_reason" and level = "event_type"
    # calculate % for reason for discordance out of each event_type
    
    if (level == "event_type") {
      
      # INVASIVE_CANCER
      INVASIVE_CANCER_match <- comparison_data |>
        filter(!INVASIVE_CANCER_detail == "Not in either") |>
        group_by(detail = INVASIVE_CANCER_detail, 
                 EVENT_TYPE_earlier,
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "INVASIVE_CANCER")

      # Stage IV
      STAGE_IV_match <- comparison_data |>
        filter(!STAGE_IV_detail == "Not in either") |>
        group_by(detail = STAGE_IV_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_IV")

      # Stage III 
      STAGE_III_match <- comparison_data |>
        filter(!STAGE_III_detail == "Not in either") |>
        group_by(detail = STAGE_III_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_III")

      # Stage III or Iv
      STAGE_III_IV_match <- comparison_data |>
        filter(!STAGE_III_IV_detail == "Not in either") |>
        group_by(detail = STAGE_III_IV_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_III or IV")

      # SITE_CODED
      SITE_CODED_match <- comparison_data |>
        group_by(detail = SITE_CODED_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "SITE_CODED")

      # MORPH_CODED
      MORPH_CODED_match <- comparison_data |>
        group_by(detail = MORPH_CODED_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "MORPH_CODED")

      # BEHAVIOUR_CODED
      BEHAVIOUR_CODED_match <- comparison_data |>
        group_by(detail = BEHAVIOUR_CODED_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "BEHAVIOUR_CODED")

      # STAGE_BEST
      STAGE_BEST_match <- comparison_data |>
        group_by(detail = STAGE_BEST_detail, 
                 EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        summarise(n = n()) |>
        group_by(EVENT_TYPE_earlier, 
                 EVENT_TYPE_later) |>
        mutate(concordance = round((n / sum(n)) * 100, 1)) |>
        filter(!detail == "Match") |>
        mutate(variable = "STAGE_BEST")
    }

    # merge concordance together for all variables
    total_concordance <- rbind(
      INVASIVE_CANCER_match,
      STAGE_IV_match,
      STAGE_III_match,
      STAGE_III_IV_match,
      SITE_CODED_match,
      MORPH_CODED_match,
      BEHAVIOUR_CODED_match,
      STAGE_BEST_match
    )

    # rename
    total_concordance <- total_concordance |>
      mutate(variable = gsub("_", "\n", variable))

    # order variables
    total_concordance$variable <- factor(total_concordance$variable,
      levels = c(
        "INVASIVE\nCANCER",
        "STAGE\nIII",
        "STAGE\nIV",
        "STAGE\nIII or IV",
        "SITE\nCODED",
        "MORPH\nCODED",
        "BEHAVIOUR\nCODED",
        "STAGE\nBEST"
      )
    )
  }

  # Change to lower case
  total_concordance <- total_concordance |>
    mutate(variable = case_when(
      variable == "STAGE\nIII" ~ "Stage III",
      variable == "STAGE\nIV" ~ "Stage IV",
      variable == "STAGE\nIII or IV" ~ "Stage III or IV",
      variable == "INVASIVE\nCANCER" ~ "Invasive cancer",
      variable == "SITE\nCODED" ~ "Topography",
      variable == "MORPH\nCODED" ~ "Morphology",
      variable == "BEHAVIOUR\nCODED" ~ "Behaviour",
      variable == "STAGE\nBEST" ~ "Stage best",
      TRUE ~ variable
    ))

  # order variables
  total_concordance$variable <- factor(total_concordance$variable,
    levels = c(
      "Invasive cancer",
      "Topography",
      "Morphology",
      "Behaviour",
      "Stage III",
      "Stage IV",
      "Stage III or IV",
      "Stage best"
    )
  )

  return(total_concordance)
}
