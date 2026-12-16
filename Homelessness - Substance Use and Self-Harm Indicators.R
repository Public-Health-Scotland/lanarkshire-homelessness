##########################################################
# HL1 Homelessness Analysis
# Alcohol, Drug and Self-Harm Hospital Activity
#
# Written by: Hiba Abdullah, hiba.abdullah@phs.scot

# Source: Source Linkage Episode Files
#
# Purpose:
# Produce individual-level hospital activity indicators
# for subsequent linkage to the HL1 homelessness analysis.
#
# Initial methodology:
# - Count flagged episode records
# - Retain separate hospital episode types
# - Include individuals across Scotland
# - One row per individual per financial year
#
# R 4.6.1
#
# Stats drive folder at:
# /conf/LIST_analytics/Lanarkshire/HSCP/Homelessness/Source Linked Analysis 2026/
##########################################################

# Load packages ---------------------------------------------------------------

pacman::p_load(arrow,
  glue,
  tidyverse,
  openxlsx2,
  tidylog,
  lubridate)

# Controls -----------------------------------------------------------------

years <- c(2324)

source_path <- "/conf/hscdiip/01-Source-linkage-files"

output_path <- paste0("/conf/LIST_analytics/Lanarkshire/HSCP/Homelessness/",
  "Source Linked Analysis 2026/Data")

# Hospital episode types ---------------------------------------------------

# Include episode types with positive alcohol, drug or
# self-harm flags identified during initial investigation.

episode_types <- c("A & E",
  "Acute-IP",
  "Acute-DC",
  "Matern-IP",
  "Matern-DC",
  "Psych-IP")

# Episode type labels ------------------------------------------------------

episode_lookup <- c("A & E" = "ae",
  "Acute-IP" = "acute_ip",
  "Acute-DC" = "acute_dc",
  "Matern-IP" = "matern_ip",
  "Matern-DC" = "matern_dc",
  "Psych-IP" = "psych_ip")

# Required variables -------------------------------------------------------

episode_vars <- c("year",
  "anon_chi",
  "smrtype",
  "alcohol_adm",
  "submis_adm",
  "selfharm_adm")

individual_vars <- c("year",
  "anon_chi")

# Indicator column names ---------------------------------------------------

indicator_names <- c("alcohol",
  "drug",
  "selfharm")

indicator_columns <- as.vector(outer(indicator_names,
    unname(episode_lookup),
    paste,
    sep = "_"))

# Read and aggregate hospital activity ------------------------------------

hospital_activity <- purrr::map(years,
  \(yr){
    
    filename <- glue(
      "{source_path}/source-episode-file-{yr}.parquet"
    )
    
    cat("\nReading episode file:", filename, "\n")
    
    
    # Open episode file ----------------------------------------------------
    
    episode_data <- open_dataset(filename)
    
    
    # Check required variables --------------------------------------------
    
    missing_vars <- setdiff(
      episode_vars,
      names(episode_data)
    )
    
    if (length(missing_vars) > 0) {
      
      stop(
        "Missing episode variables: ",
        paste(missing_vars, collapse = ", ")
      )
      
    }
    
    
    # Filter and aggregate episode records --------------------------------
    
    # Only records with at least one positive flag are retained.
    # This reduces the volume of data before collect().
    #
    # An episode can contribute to more than one indicator.
    
    activity <- episode_data %>%
      select(all_of(episode_vars)) %>%
      filter(
        year == yr,
        smrtype %in% episode_types,
        !is.na(anon_chi),
        alcohol_adm == "Y" |
          submis_adm == "Y" |
          selfharm_adm == "Y"
      ) %>%
      group_by(year, anon_chi, smrtype) %>%
      summarise(
        alcohol = sum(
          if_else(alcohol_adm == "Y", 1L, 0L, missing = 0L)
        ),
        
        drug = sum(
          if_else(submis_adm == "Y", 1L, 0L, missing = 0L)
        ),
        
        selfharm = sum(
          if_else(selfharm_adm == "Y", 1L, 0L, missing = 0L)
        ),
        
        .groups = "drop"
      ) %>%
      collect()
    
    
    # Apply episode type labels -------------------------------------------
    
    activity <- activity %>%
      mutate(
        smrtype = recode(
          smrtype,
          !!!episode_lookup
        )
      )
    
    
    # Reshape to individual-level output ----------------------------------
    
    activity <- activity %>%
      pivot_wider(
        id_cols = c(year, anon_chi),
        names_from = smrtype,
        values_from = c(
          alcohol,
          drug,
          selfharm
        ),
        names_glue = "{.value}_{smrtype}",
        values_fill = 0
      )
    
    
    # Ensure all indicator columns exist ----------------------------------
    
    # Some episode types may have no positive records
    # in a particular financial year.
    
    missing_indicators <- setdiff(
      indicator_columns,
      names(activity)
    )
    
    if (length(missing_indicators) > 0) {
      
      activity[missing_indicators] <- 0L
      
    }
    
    
    # Arrange columns ------------------------------------------------------
    
    activity <- activity %>%
      select(year,
        anon_chi,
        all_of(indicator_columns))
    
    
    # Read individual identifiers -----------------------------------------
    
    # The Individual file provides the Scotland-wide
    # individual-year population.
    #
    # This ensures individuals without flagged hospital
    # activity are also included in the final output.
    
    individual_file <- glue("{source_path}/source-individual-file-{yr}.parquet")
    
    cat("\nReading individual file:", individual_file, "\n")
    
    individuals <- open_dataset(individual_file) %>%
      select(all_of(individual_vars)) %>%
      filter(year == yr,
        !is.na(anon_chi)) %>%
      distinct() %>%
      collect()
    
    
    # Join hospital indicators to individuals -----------------------------
    
    activity <- individuals %>%
      left_join(
        activity,
        by = c("year", "anon_chi"),
        relationship = "one-to-one"
      )
    
    
    # Replace missing activity counts with zero ---------------------------
    
    activity <- activity %>%
      mutate(across(
          all_of(indicator_columns),
          ~ replace_na(.x, 0)))
    
    
    # Final column order ---------------------------------------------------
    
    activity <- activity %>%
      select(anon_chi,
        year,
        all_of(indicator_columns)) %>%
      arrange(anon_chi)
    
    
    cat("\nCompleted financial year:", yr, "\nIndividuals:", nrow(activity),
      "\n")
    
    return(activity)
    
  }
) %>%
  list_rbind()


# Final checks -------------------------------------------------------------

# Confirm one row per individual per financial year.

duplicate_check <- hospital_activity %>%
  count(year, anon_chi) %>%
  filter(n > 1)

if (nrow(duplicate_check) > 0) {
  
  stop("Duplicate individual-year records found in hospital activity output.")
  
}

# Check indicator totals 

indicator_summary <- hospital_activity %>%
  group_by(year) %>%
  summarise(across(all_of(indicator_columns), sum),
    .groups = "drop")

print(indicator_summary, width = Inf)

# Check output structure

cat("\nFinal output dimensions:\n")

print(dim(hospital_activity))

cat("\nFinal output variables:\n")

print(names(hospital_activity))

# Check missing identifiers in flagged A&E records

episode_file <- arrow::open_dataset("/conf/hscdiip/01-Source-linkage-files/source-episode-file-2324.parquet")

ae_check <- episode_file %>%
  filter(
    smrtype == "A & E",
    alcohol_adm == "Y"
  ) %>%
  summarise(
    total_flagged = n(),
    missing_chi = sum(
      if_else(is.na(anon_chi), 1L, 0L)
    ),
    valid_chi = sum(
      if_else(!is.na(anon_chi), 1L, 0L)
    )
  ) %>%
  collect()

print(ae_check)

# Sense check all hospital activity indicators

episode_check <- episode_file %>%
  filter(
    year == "2324",
    smrtype %in% episode_types,
    !is.na(anon_chi)
  ) %>%
  group_by(smrtype) %>%
  summarise(
    alcohol = sum(if_else(alcohol_adm == "Y", 1L, 0L, missing = 0L)),
    drug = sum(if_else(submis_adm == "Y", 1L, 0L, missing = 0L)),
    selfharm = sum(if_else(selfharm_adm == "Y", 1L, 0L, missing = 0L)),
    .groups = "drop"
  ) %>%
  collect() %>%
  mutate(smrtype = recode(smrtype, !!!episode_lookup)) %>%
  pivot_longer(
    cols = c(alcohol, drug, selfharm),
    names_to = "indicator",
    values_to = "source_total"
  ) %>%
  mutate(
    variable = paste(indicator, smrtype, sep = "_")
  ) %>%
  select(variable, source_total)

output_check <- indicator_summary %>%
  pivot_longer(
    cols = -year,
    names_to = "variable",
    values_to = "output_total"
  ) %>%
  select(variable, output_total)

reconciliation <- episode_check %>%
  full_join(output_check, by = "variable") %>%
  mutate(
    difference = source_total - output_total
  ) %>%
  arrange(variable)

print(reconciliation, n = Inf, width = Inf)

if (
  anyNA(reconciliation$source_total) ||
  anyNA(reconciliation$output_total) ||
  any(reconciliation$difference != 0)
) {
  
  stop("Hospital activity indicators do not reconcile with source data.")
  
} else {
  
  cat("\nAll hospital activity indicators reconcile successfully.\n")
  
}

# Save output --------------------------------------------------------------

output_file <- glue("{output_path}/hospital_activity_individual_{fromto}_{date}.parquet",
  fromto = ifelse(
    length(years) == 1,
    years,
    paste0(min(years), "-", max(years))),
  date = format(Sys.Date(), "%Y-%m-%d"))

write_parquet(hospital_activity,
  output_file)

cat("\nHospital activity output saved to:\n")

cat(output_file, "\n")

### END OF SCRIPT ###