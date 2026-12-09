library(shiny)
library(dplyr)
library(purrr)
library(ggplot2)
library(readr)
library(stringr)
library(tibble)
library(DT)


data_path <- "data/study-sociofeed_date-1990_data.csv"

if (!file.exists(data_path)) {
  stop("The Sociofeed dataset is unavailable.")
}

sociofeed <- read_csv(data_path, show_col_types = FALSE)

wholevparts <- read_csv(
  "data/study-wholevparts_date-1988_data.csv",
  show_col_types = FALSE
)

# Script 10 exports the authoritative overview and manifest.
overview <- read_csv("data/rolls_collection_overview(Overview).csv",
                     locale = locale(encoding = "Windows-1252"), show_col_types = FALSE,
                     na = c("", "NA"))
overview_original_columns <- names(overview)
study_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == "mac_protion" & !is.na(x)] <- "mac_portion"
  x
}
manifest <- read_csv("data/study_manifest.csv", show_col_types = FALSE,
                     col_types = cols(.default = col_character()))
stopifnot(all(c("study", "dashboard_name", "Dataset", "destination") %in% names(manifest)))
manifest$study <- study_key(manifest$study)
# The exported overview is already category-filtered. Include manifest-only studies.
adult_study_ids <- unique(na.omit(c(study_key(overview$study), manifest$study)))
# Shared study labels: collection overview years and assignment names.
canonical_study_labels <- c(
  "11day_ps" = "2004 Eleven-Day Portion Size",
  "1day_edxfat" = "1999 One-Day Density Fat",
  "2day_ed" = "1996/2006 Two-Day Energy Density",
  "2day_ps" = "2002 Two-Day Portion Size",
  "2day_psxed" = "2003 Two-Day Portion Density",
  "5day_ed" = "2016 Five-Day Energy Density",
  "5day_fv" = "2017 Five-Day Veg Fruit",
  "5day_ps" = "2015 Five-Day Portion Size",
  "air_preload" = "1999 Air Volume Satiety",
  "apple_preload" = "2005 Apple Form Preload",
  "bev_ps" = "2004 Beverage Portion Size",
  "bev_type" = "2003 Beverage Type Intake",
  "buffet_plate_size" = "Buffet Plate Size",
  "cafeteria_ps" = "2002 Restaurant Portion Size",
  "carrot_ps" = "2006 Carrot Portion Kids",
  "cereal_vol" = "2011 Cereal Volume Breakfast",
  "cereal_vol_kids" = "2011 Cereal Volume Kids",
  "chef_ed" = "2008 Chef Menu Calories",
  "chef_ps" = "2004 Chef Portion Opinions",
  "chip_ps" = "2001 Chip Portion Size",
  "depo" = "1997 Hormone Contraceptive and Intake",
  "eatdis" = "1990/1991 ED Behavior Olfaction",
  "eatdis_deprivation" = "ED Overnight Fast",
  "eatdis_mealtime" = "ED Mealtime Video",
  "eatdis_salad_preload" = "1990 ED Salad Preload",
  "eatdis_vas_hourly" = "ED Hourly Ratings",
  "eatdis_yogurt" = "Bulimia Yogurt Preload",
  "ed_info" = "2000 Energy Density Information",
  "ed_methods" = "2010 Energy Density Methods",
  "ed_weightloss" = "2003 Energy Density Weightloss",
  "edxe" = "2009 Entree Content Density",
  "edxfat" = "1997 Energy Density Fat",
  "edxps" = "2001 Density Portion Combined",
  "elderly_cookie" = "1996 Older Adult Cookie Intake",
  "elderly_yogurt_preload" = "1992 Older Adults Yogurt Preload",
  "entrée_int" = "2010 Entree Satiety Assessment",
  "fat_pref" = "2000 Fat Preference Survey",
  "fruit_veg_ps" = "2008 Fruit Veg Portion",
  "fv_variety" = "2011 Fruit Veg Snack",
  "ig_volume_preload" = "1997 IG Liquid Volume",
  "iv_ig_preloads" = "1991 Nutrient Delivery IV IG",
  "kids_mac" = "1995 Kids Macaroni Portion",
  "kids_psxed" = "2013 Preschool Density Portion",
  "leaps_weightloss" = "2012 LEAPS Weightloss Trial",
  "lemonade_meals" = "1991 Lemonade Meal Intake",
  "liquid_vas" = "2002 Liquid Taste Ratings",
  "mac_ed" = "2005 Kids Macaroni Density",
  "mac_edxps" = "2006 Kids ED x PS",
  "mac_portion" = "2000 Macaroni Portion Size",
  "mac_ps_birch" = "2007 Macaroni Portion Birch",
  "milk_edxps" = "2014 Milk Type Amount",
  "milk_sss" = "1997 Milk Volume Satiety",
  "milk_sss_tastetest" = "1997 Milk Satiety TasteTest",
  "nutred_hormones" = "2010 ED Hormones Weightloss",
  "olestra_chip" = "1994 Olestra Chip Labels",
  "olestra_soup_preload" = "1993 Olestra Soup Preload",
  "peanut_vas" = "1996 Peanut Taste Ratings",
  "plate_size" = "2002 Plate Size Intake",
  "plate_spoon_size" = "Plate Spoon Size",
  "platesize_series" = "2002-2005 Platesize Series",
  "png_fat" = "1997 PNG Fat Preload",
  "portion_choice" = "2015 Portion Option Choice",
  "portion_survey" = "2020 Portion Selection Liking",
  "premier_ed" = "2004 PREMIER Energy Density",
  "protien_dose" = "2008 Protein Content Dose",
  "ps_cost" = "2015 Meal Cost Portion",
  "ps_est" = "2002 Portion Size Estimation",
  "ps_susceptibility" = "2013 Portion Susceptibility Meal",
  "ps_susceptibility_leaps" = "2013 Trained Portion Susceptibility",
  "ps_togo" = "2016 Doggy Bag Portion",
  "psxsatiety" = "2017 Bite Rate Portion",
  "psxvariety" = "2022 Sequential vs Simultaneous Variety",
  "reno_diet_records" = "2000 Reno Diet Records",
  "riseq" = "2019 Reasons Stop Eating",
  "salad_preload" = "2003 Salad Course Preload",
  "salad_timing" = "2006 Salad Timing Satiety",
  "salad_timing2" = "2008 Salad Timing Followup",
  "sand_ps" = "2001 Sandwich Portion Size",
  "selfserve_snack" = "2020 Self-Serve Snack Choice",
  "sibutramine" = "1995 Sibutramine Food Intake",
  "snack_air" = "2004 Snack Air Incorporation",
  "sociofeed_dannys_dinner" = "1990 Social Facilitation",
  "soup_casserole_preload" = "1988 Soup Casserole Water",
  "soup_preload" = "2006 Soup Preload Variety",
  "soup_preload_time" = "1999 Soup Preload Timing",
  "soup_ps" = "2009 Vegetable Soup Portion",
  "soup_wl" = "2001 Soup Weight Loss",
  "sss_pasta" = "1997 Pasta Sensory Satiety",
  "sss_yogurt" = "1990 Yogurt Satiety by Age",
  "tomato_snack" = "2012 Tomato Snack Intake",
  "veg_add_sub" = "2007 Vegetable Portion Strategy",
  "veg_ed" = "2008 Hidden Vegetable Density",
  "veg_ed_kids" = "2010 Kids Hidden Vegetables",
  "veg_palitability" = "2018 Vegetable Flavor Portion",
  "veg_variety" = "2007/2008 Vegetable Variety Adults",
  "volume_preload" = "1996 Volume Satiety Men",
  "volume_preload_tastetest" = "1996 Volume Satiety TasteTest",
  "waterin_out" = "1997 Water In Out",
  "whole_vs_parts" = "1988 Sandwich Unit Size",
  "yogurt_preload" = "1991 Yogurt Preload Info"
)
study_name <- function(x) {
  key <- tolower(trimws(as.character(x)))
  key[key == "mac_protion" & !is.na(key)] <- "mac_portion"
  key <- sub("^[0-9]{4}_", "", key)
  aliases <- c(mac_ps = "mac_portion", sandwich_ps = "sand_ps", ps_choice = "portion_choice", sss_age_yogurt = "sss_yogurt", ivig_preload = "iv_ig_preloads", edxps_entree = "entrée_int", eatdis_hourly = "eatdis_vas_hourly")
  hit <- match(key, names(aliases)); key[!is.na(hit)] <- unname(aliases[hit[!is.na(hit)]])
  label <- unname(canonical_study_labels[key])
  fallback <- str_to_title(str_replace_all(key, "_", " "))
  ifelse(is.na(label) | !nzchar(label), fallback, label)
}

keep_adult <- function(dat) {
  dat$study <- study_key(dat$study)
  dat[dat$study %in% adult_study_ids, , drop = FALSE]
}
overview <- keep_adult(overview)

# ============================================================
# DATA QUALITY
# ============================================================
# Generated by the rolls-metadata pipeline.
#
# Study-level groups:
#   All data
#   Measured intake
#   Macronutrient intake
#   Total intake
#   Questionnaire data

data_quality_path <- "data/dashboard_data_quality.csv"
dataset_data_quality_path <- "data/dashboard_dataset_data_quality.csv"

if (!file.exists(data_quality_path)) {
  stop("Study-level data quality information is unavailable.")
}

if (!file.exists(dataset_data_quality_path)) {
  stop("Dataset-level data quality information is unavailable.")
}

data_quality <- read_csv(
  data_quality_path,
  show_col_types = FALSE,
  na = c("", "NA")
)
data_quality <- keep_adult(data_quality)

dataset_data_quality <- read_csv(
  dataset_data_quality_path,
  show_col_types = FALSE,
  na = c("", "NA")
)
dataset_data_quality <- keep_adult(dataset_data_quality)

variable_completeness_path <- "data/dashboard_variable_completeness.csv"

if (!file.exists(variable_completeness_path)) {
  stop(
    paste0(
      "The variable-level completeness CSV was not found.\n\n",
      "Copy outputs/dashboard_variable_completeness.csv from the rolls-metadata project to:\n",
      "app/data/dashboard_variable_completeness.csv"
    )
  )
}

variable_completeness <- read_csv(
  variable_completeness_path,
  show_col_types = FALSE,
  na = c("", "NA")
)
variable_completeness <- keep_adult(variable_completeness)

variable_completeness_required <- c(
  "study",
  "Dataset",
  "Variable",
  "Type",
  "Total observations",
  "Complete observations",
  "Missing observations",
  "% complete",
  "% missing"
)

variable_completeness_missing <- setdiff(
  variable_completeness_required,
  names(variable_completeness)
)

if (length(variable_completeness_missing) > 0) {
  stop(
    paste(
      "The variable-level completeness CSV is missing these required columns:",
      paste(variable_completeness_missing, collapse = ", ")
    )
  )
}

variable_completeness <- variable_completeness %>%
  mutate(
    study = as.character(study),
    study_display = study_name(study)
  )

dataset_explorer_study_choices <- sort(unique(variable_completeness$study_display))
dataset_explorer_variable_choices <- sort(unique(variable_completeness$Variable))

data_quality_required <- c(
  "study",
  "# variables observed",
  "Total data points",
  "Total missing",
  "% missing overall",
  "% data present",
  "Mean % missing by participant",
  "Range of % missing by participant",
  "# complete cases",
  "# participants ≥85% complete",
  "Intake macros computed"
)

dataset_data_quality_required <- c(
  "study",
  "Dataset",
  "# variables observed",
  "Total data points",
  "Total missing",
  "% missing overall",
  "% data present",
  "Mean % missing by participant",
  "Range of % missing by participant",
  "# complete cases",
  "# participants ≥85% complete"
)

data_quality_missing <- setdiff(data_quality_required, names(data_quality))
dataset_data_quality_missing <- setdiff(
  dataset_data_quality_required,
  names(dataset_data_quality)
)

if (length(data_quality_missing) > 0) {
  stop(
    paste(
      "The study-level dashboard data quality CSV is missing these required columns:",
      paste(data_quality_missing, collapse = ", ")
    )
  )
}

if (length(dataset_data_quality_missing) > 0) {
  stop(
    paste(
      "The dataset-level dashboard data quality CSV is missing these required columns:",
      paste(dataset_data_quality_missing, collapse = ", ")
    )
  )
}

data_quality <- data_quality %>%
  mutate(
    study = as.character(study),
    study_display = study_name(study),
    `Data group` = factor(
      `Data group`,
      levels = c(
        "All data",
        "Demographic data",
        "Measured intake",
        "Macronutrient intake",
        "Questionnaire data"
      )
    )
  )

# Remove only records that are actually the mealtime dataset/study.
# Keep the regular 1992 EatDis deprivation study.
data_quality <- data_quality %>%
  filter(
    !str_detect(
      study,
      regex("mealtime", ignore_case = TRUE)
    ),
    !str_detect(
      study_display,
      regex("mealtime", ignore_case = TRUE)
    )
  )

dataset_data_quality <- dataset_data_quality %>%
  mutate(
    study = as.character(study),
    study_display = study_name(study)
  ) %>%
  filter(
    !str_detect(
      study,
      regex("mealtime", ignore_case = TRUE)
    ),
    !str_detect(
      study_display,
      regex("mealtime", ignore_case = TRUE)
    ),
    !str_detect(
      Dataset,
      regex("mealtime", ignore_case = TRUE)
    )
  )

# Build the dropdown after removing only the mealtime entry.
data_quality_study_choices <- sort(
  unique(data_quality$study_display)
)

overview_required <- c(
  "study", "year", "location", "sample_age", "sample_sex",
  "dataset", "study_n", "sub_n", "pub_doi"
)

overview_missing <- setdiff(overview_required, names(overview))

if (length(overview_missing) > 0) {
  stop(
    paste(
      "The overview file is missing these required columns:",
      paste(overview_missing, collapse = ", ")
    )
  )
}

# Variables marked 1 are treated as present. Blank cells, 0, 2, and text such
# as "missing" do not count as a positive occurrence in the filters.
positive_flag <- function(x) {
  numeric_x <- suppressWarnings(as.numeric(as.character(x)))
  !is.na(numeric_x) & numeric_x == 1
}

# Standardize condition-group naming across curated datasets.
# New curated files should use cond_label. Older files with cond still work.
standardize_cond_label <- function(dat) {
  if (!"cond_label" %in% names(dat) && "cond" %in% names(dat)) {
    dat <- dat %>% rename(cond_label = cond)
  }
  
  if ("cond_label" %in% names(dat)) {
    dat <- dat %>%
      mutate(cond_label = as.character(cond_label))
  }
  
  dat
}

format_doi_links <- function(x, study_name) {
  if (is.na(x) || !nzchar(str_trim(as.character(x)))) {
    return("")
  }
  
  doi_values <- str_split(as.character(x), "\\s*;\\s*", simplify = FALSE)[[1]]
  doi_values <- str_trim(doi_values)
  doi_values <- doi_values[nzchar(doi_values)]
  
  study_word <- str_split(
    str_trim(str_to_title(str_replace_all(as.character(study_name), "_", " "))),
    "\\s+",
    simplify = FALSE
  )[[1]][1]
  
  links <- vapply(
    seq_along(doi_values),
    function(i) {
      doi_value <- doi_values[i]
      link_url <- doi_value
      
      if (!str_detect(link_url, regex("^https?://", ignore_case = TRUE))) {
        link_url <- paste0(
          "https://doi.org/",
          str_remove(link_url, regex("^doi:\\s*", ignore_case = TRUE))
        )
      }
      
      link_text <- if (length(doi_values) > 1) {
        paste("Paper", i, "DOI")
      } else {
        "Paper DOI"
      }
      
      paste0(
        '<a href="',
        htmltools::htmlEscape(link_url, attribute = TRUE),
        '" target="_blank" rel="noopener noreferrer">',
        htmltools::htmlEscape(link_text),
        '</a>'
      )
    },
    character(1)
  )
  
  paste(links, collapse = "<br>")
}

numeric_like_variables <- function(dat) {
  names(dat)[vapply(
    dat,
    function(x) {
      if (is.numeric(x)) {
        return(TRUE)
      }
      
      x_chr <- as.character(x)
      nonmissing <- !is.na(x_chr) & nzchar(str_trim(x_chr))
      
      if (sum(nonmissing) == 0) {
        return(FALSE)
      }
      
      converted <- suppressWarnings(as.numeric(x_chr[nonmissing]))
      mean(!is.na(converted)) >= 0.95
    },
    logical(1)
  )]
}

numeric_values <- function(x) {
  if (is.numeric(x)) {
    return(x)
  }
  suppressWarnings(as.numeric(as.character(x)))
}

study_method_choices <- c(
  "Sensory-specific satiety" = "sss",
  "Preload before measured intake" = "preload_used",
  "Energy-density manipulation" = "ed_manipulation",
  "Portion-size manipulation" = "ps_manipulation",
  "Volume manipulation" = "volume_manipulation",
  "Fat-content manipulation" = "fat_manipulation",
  "Food-form manipulation" = "food_form",
  "Microstructure / coded videos" = "microstructure",
  "Eating-disorder sample" = "eating_disorder",
  "Weight-loss sample or intervention" = "weight_loss",
  "Obesity sample" = "obesity",
  "Social-context manipulation" = "social_context"
)

study_method_choices <- study_method_choices[
  study_method_choices %in% names(overview)
]

demographic_choices <- c(
  "Age" = "age",
  "Sex" = "sex",
  "Race" = "race",
  "Socioeconomic status" = "ses",
  "BMI" = "bmi"
)

demographic_choices <- demographic_choices[
  demographic_choices %in% names(overview)
]

intake_measure_choices <- c(
  "Recall intake" = "recall_intake",
  "Measured intake" = "measured_intake",
  "Pre/post-meal questions" = "pre_post_meal_q",
  "Food preference" = "food_preference",
  "Eating duration" = "eat_duration",
  "Substance use" = "substance_use",
  "Current-status questions" = "current_status_q"
)

intake_measure_choices <- intake_measure_choices[
  intake_measure_choices %in% names(overview)
]

nutrient_columns <- intersect(
  c("cho_intake", "fat_intake", "pro_intake", "fiber_intake"),
  names(overview)
)

questionnaire_choices <- c(
  "Zung" = "zung",
  "EAT" = "eat",
  "EDI" = "edi",
  "EI" = "ei",
  "Beck" = "beck",
  "BSQ" = "bsq",
  "QEWP-R" = "qewp-r",
  "DEBQ" = "debq",
  "PFS" = "pfs",
  "CFQ" = "cfq",
  "UPSIT" = "upsit"
)

questionnaire_choices <- questionnaire_choices[
  questionnaire_choices %in% names(overview)
]

if (!"dashboard_name" %in% names(overview)) overview$dashboard_name <- NA_character_

overview <- overview %>%
  filter(!is.na(study) & nzchar(str_trim(as.character(study)))) %>%
  mutate(
    study = as.character(study),
    dataset = as.character(dataset),
    study_display = study_name(study),
    dataset_display = if_else(
      is.na(dataset) | !nzchar(str_trim(dataset)),
      "",
      str_to_title(str_replace_all(dataset, "_", " "))
    )
  ) %>%
  add_count(study, name = "rows_in_study") %>%
  mutate(
    sample_size = if_else(
      rows_in_study > 1 & !is.na(suppressWarnings(as.numeric(sub_n))),
      suppressWarnings(as.numeric(sub_n)),
      suppressWarnings(as.numeric(study_n))
    )
  )

location_choices <- sort(unique(na.omit(as.character(overview$location))))
year_choices <- sort(unique(na.omit(overview$year)))
age_group_choices <- sort(unique(na.omit(as.character(overview$sample_age))))
sex_composition_choices <- sort(unique(na.omit(as.character(overview$sample_sex))))

# Standardize the condition column across datasets. Curated files should
# ultimately use cond_label directly; older files using cond are supported.
sociofeed <- standardize_cond_label(sociofeed)
wholevparts <- standardize_cond_label(wholevparts)

required_columns <- c("id", "cond_label")
missing_required <- setdiff(required_columns, names(sociofeed))

if (length(missing_required) > 0) {
  stop(
    paste(
      "The Sociofeed file is missing these required columns:",
      paste(missing_required, collapse = ", ")
    )
  )
}

sociofeed <- sociofeed %>%
  mutate(
    across(
      -any_of(c("id", "cond_label")),
      ~ suppressWarnings(as.numeric(.x))
    ),
    cond_label = case_when(
      cond_label == "soc" ~ "Social eating",
      cond_label == "ind" ~ "Individual eating",
      TRUE ~ as.character(cond_label)
    ),
    sex_label = case_when(
      sex == 1 ~ "Sex 1",
      sex == 2 ~ "Sex 2",
      TRUE ~ as.character(sex)
    )
  )

# Keep Wholes vs Parts condition values as they appear in the curated data
# (currently a and b), but ensure the grouping variable is cond_label.
if ("cond_label" %in% names(wholevparts)) {
  wholevparts <- wholevparts %>%
    mutate(cond_label = as.character(cond_label))
}

blue <- "#0072B2"
orange <- "#E69F00"
sky_blue <- "#56B4E9"
bluish_green <- "#009E73"

condition_palette <- c(
  "Social eating" = blue,
  "Individual eating" = orange
)

plot_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(size = 11),
    axis.text.x = element_text(angle = 25, hjust = 1),
    panel.grid.minor = element_blank(),
    legend.title = element_blank()
  )

safe_stat <- function(x, fun) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  fun(x, na.rm = TRUE)
}

summary_by_variable <- function(dat, selected_vars) {
  selected_vars <- selected_vars[selected_vars %in% names(dat)]
  
  map_dfr(selected_vars, function(v) {
    dat %>%
      group_by(cond_label) %>%
      summarise(
        Variable = v,
        n = sum(!is.na(.data[[v]])),
        Mean = round(safe_stat(.data[[v]], mean), 2),
        Median = round(safe_stat(.data[[v]], median), 2),
        SD = round(safe_stat(.data[[v]], sd), 2),
        Min = round(safe_stat(.data[[v]], min), 2),
        Max = round(safe_stat(.data[[v]], max), 2),
        Missing = sum(is.na(.data[[v]])),
        .groups = "drop"
      ) %>%
      relocate(Variable, cond_label)
  })
}

make_violin_plot <- function(dat, variable, title, x_label) {
  plot_data <- dat %>%
    transmute(
      cond_label,
      Value = suppressWarnings(as.numeric(.data[[variable]]))
    ) %>%
    filter(!is.na(Value), !is.na(cond_label))
  
  validate(need(nrow(plot_data) > 0, "No usable numeric values are available."))
  
  ggplot(
    plot_data,
    aes(x = Value, y = cond_label, fill = cond_label)
  ) +
    geom_violin(
      trim = FALSE,
      alpha = 0.45,
      color = "gray35",
      orientation = "y"
    ) +
    geom_point(
      position = position_jitter(width = 0, height = 0.12),
      size = 2,
      alpha = 0.70
    ) +
    scale_fill_manual(values = condition_palette) +
    labs(
      title = title,
      subtitle = "Each point represents a participant observation.",
      x = x_label,
      y = NULL
    ) +
    plot_theme +
    theme(legend.position = "none")
}

sociofeed_prepost <- tibble(
  Measure = c(
    "Alert",
    "Hunger",
    "Anxiety",
    "Fullness",
    "Relaxed",
    "Thirst",
    "Tense",
    "Prospective consumption",
    "Sleepy",
    "Nauseous"
  ),
  Pre = c(
    "alert_pre",
    "hunger_pre",
    "anxiety_pre",
    "fullness_pre",
    "relaxed_pre",
    "thirst_pre",
    "tense_pre",
    "prosp_cons_pre",
    "sleepy_pre",
    "nauseous_pre"
  ),
  Post = c(
    "alert_post",
    "hunger_post",
    "anxiety_post",
    "fullness_post",
    "relaxed_post",
    "thirst_post",
    "tense_post",
    "prosp_cons_post",
    "sleepy_post",
    "nauseous_post"
  )
) %>%
  filter(Pre %in% names(sociofeed), Post %in% names(sociofeed))

make_prepost_long <- function(dat, lookup) {
  if (nrow(lookup) == 0) {
    return(tibble())
  }
  
  map_dfr(seq_len(nrow(lookup)), function(i) {
    dat %>%
      transmute(
        id,
        cond_label,
        Measure = lookup$Measure[i],
        Pre = .data[[lookup$Pre[i]]],
        Post = .data[[lookup$Post[i]]],
        Change = Post - Pre
      )
  })
}

sociofeed_change_long <- make_prepost_long(
  sociofeed,
  sociofeed_prepost
)


nutrition_choices <- c(
  "Total Calories" = "total_cal",
  "Dessert Calories" = "dsrt_cal",
  "Protein Calories" = "total_pro_cal",
  "Carbohydrate Calories" = "total_cho_cal",
  "Fat Calories" = "total_fat_cal",
  "Protein Percent" = "pro_perc_cal",
  "Carbohydrate Percent" = "cho_perc_cal",
  "Fat Percent" = "fat_perc_cal",
  "Total Fat" = "total_fat",
  "Total Carbohydrates" = "total_cho",
  "Total Protein" = "total_pro"
)

nutrition_choices <- nutrition_choices[
  nutrition_choices %in% names(sociofeed)
]

food_items <- c(
  "spaghetti",
  "meat_sauce",
  "veg_sauce",
  "lettuce",
  "tomato",
  "cucumber",
  "lowcal_dressing",
  "dressing",
  "roll",
  "margarine",
  "cookie",
  "sorbet",
  "icecream"
)

food_choices <- setNames(
  food_items[food_items %in% names(sociofeed)],
  str_to_title(
    str_replace_all(
      food_items[food_items %in% names(sociofeed)],
      "_",
      " "
    )
  )
)

food_metric_suffixes <- c(
  "Amount" = "",
  "Calories" = "_cal",
  "Fat" = "_fat",
  "Carbohydrates" = "_cho",
  "Protein" = "_pro"
)

numeric_variables <- setdiff(
  numeric_like_variables(sociofeed),
  "id"
)


# Load only files explicitly listed in the exported manifest.
# Each label includes the study and dataset to distinguish repeated filenames.
manifest <- manifest %>% distinct(destination, .keep_all = TRUE)
manifest$path <- file.path("data", manifest$destination)
manifest$label <- make.unique(paste(study_name(manifest$study), manifest$Dataset, sep = " — "))

# Psych-DS dictionaries are scoped to the study, never shared across studies.
condition_candidates <- function(dat) {
  n <- names(dat)
  unique(c(intersect(c("portion_size", "portion_cond", "ps", "cond_label", "cond", "condition", "ed"), n),
           n[grepl("(^|_)(cond|condition)(_|$)", n, ignore.case = TRUE)]))
}
condition_title <- function(v) {
  if (v %in% c("portion_size", "portion_cond", "ps")) return("Portion size")
  if (v == "ed") return("Energy density")
  if (v %in% c("cond", "cond_label", "condition")) return("Study condition")
  stringr::str_to_title(gsub("_", " ", v))
}
read_study_dictionary <- function(path, study) {
  candidates <- c(file.path(dirname(dirname(path)), "dataset_description.json"),
                  file.path("data", "study_metadata", study, "dataset_description.json"))
  hit <- candidates[file.exists(candidates)]
  if (length(hit) && requireNamespace("jsonlite", quietly = TRUE)) {
    doc <- tryCatch(jsonlite::fromJSON(hit[1], simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(doc$variableMeasured)) return(doc$variableMeasured)
  }
  if (identical(study, "whole_vs_parts")) return(list(list(name = "cond", description = "Sandwich presentation", valueReference = list(list(value = "a", label = "whole"), list(value = "b", label = "parts")))))
  list()
}
apply_dictionary <- function(dat, dictionary) {
  for (entry in dictionary) {
    v <- entry$name
    if (length(v) != 1L || !v %in% names(dat) || !length(entry$valueReference)) next
    refs <- entry$valueReference
    if (!is.list(refs) || !all(vapply(refs, is.list, logical(1)))) next
    codes <- vapply(refs, function(r) if (length(r$value) == 1L) as.character(r$value) else NA_character_, character(1))
    labels <- vapply(refs, function(r) if (length(r$label) == 1L) as.character(r$label) else NA_character_, character(1))
    ok <- !is.na(codes) & !is.na(labels) & nzchar(labels)
    if (!any(ok)) next
    x <- as.character(dat[[v]]); i <- match(x, codes[ok]); x[!is.na(i)] <- labels[ok][i[!is.na(i)]]
    dat[[v]] <- factor(x, levels = unique(c(labels[ok], x[!is.na(x)])))
  }
  for (v in condition_candidates(dat)) if (!is.factor(dat[[v]])) dat[[v]] <- factor(dat[[v]])
  attr(dat, "dictionary") <- dictionary
  dat
}
condition_name <- function(dat, v) {
  for (entry in attr(dat, "dictionary")) {
    if (identical(entry$name, v) && length(entry$description) == 1L && nzchar(entry$description)) return(entry$description)
  }
  condition_title(v)
}
condition_choices <- function(dat) {
  v <- as.character(condition_candidates(dat))
  if (!length(v)) return(character(0))
  setNames(v, make.unique(vapply(v, function(x) condition_name(dat, x), character(1))))
}
# Only join condition membership from intake when a participant identifier is present.
# For repeated visits, each participant is represented once per observed condition.
add_intake_membership <- function(dat, key, study, lookup, manifest) {
  if (length(condition_candidates(dat))) return(dat)
  if (!"id" %in% names(dat)) return(dat)
  keys <- manifest$label[manifest$study == study & grepl("intake", manifest$Dataset, ignore.case = TRUE)]
  keys <- intersect(keys, names(lookup))
  if (length(keys) != 1L) return(dat)
  source <- lookup[[keys[1]]]; vars <- condition_candidates(source)
  if (!length(vars) || !"id" %in% names(source)) return(dat)
  v <- vars[1]; join_keys <- intersect(c("id", "session", "visit", "run"), intersect(names(dat), names(source)))
  membership <- unique(source[, c(join_keys, v), drop = FALSE]); membership <- membership[complete.cases(membership), , drop = FALSE]
  if (anyDuplicated(dat[join_keys])) return(dat)
  result <- merge(dat, membership, by = join_keys, all.x = TRUE, sort = FALSE)
  attr(result, "dictionary") <- c(attr(dat, "dictionary"), attr(source, "dictionary"))
  result
}
load_manifest_dataset <- function(path, study) {
  if (!file.exists(path)) return(NULL)
  tryCatch(apply_dictionary(read_csv(path, show_col_types = FALSE,
                                     col_types = cols(.default = col_character()), na = c("", "NA", "n/a")),
                            read_study_dictionary(path, study)), error = function(e) { warning(conditionMessage(e)); NULL })
}
study_lookup <- setNames(Map(load_manifest_dataset, manifest$path, manifest$study), manifest$label)
study_lookup <- Filter(Negate(is.null), study_lookup)
if (!length(study_lookup)) warning("No manifest datasets could be loaded.")

# Shared, manifest-driven specialized explorers.
explorer_group <- function(dat, selected = NULL) {
  vars <- condition_candidates(dat)
  v <- if (length(selected) && selected %in% vars) selected else if (length(vars)) vars[1] else NULL
  title <- if (length(v)) condition_name(dat, v) else "Condition"
  dat$cond_label <- if (length(v)) as.character(dat[[v]]) else rep("All observations", nrow(dat))
  dat$cond_label[is.na(dat$cond_label) | dat$cond_label == ""] <- "Unspecified"
  attr(dat, "condition_title") <- title
  dat
}
prepost_pairs <- function(dat) {
  vars <- numeric_like_variables(dat)
  pre <- vars[grepl("(^pre_|_pre$)", vars, ignore.case = TRUE)]
  post <- vars[grepl("(^post_|_post$)", vars, ignore.case = TRUE)]
  stem <- function(x) sub("_(pre|post)$", "", sub("^(pre|post)_", "", tolower(x)))
  # Exclude packaging weights and other non-rating measurements.
  pre <- pre[grepl("hunger|full|desire|eat|thirst|alert|anxi|relax|tense|sleep|nause|taste|appearance|pros|satiet|pleasant|liking|palat|satisf", stem(pre))]
  idx <- match(stem(pre), stem(post))
  keep <- !is.na(idx) & !duplicated(stem(pre))
  pre <- pre[keep]; post <- post[idx[keep]]
  usable <- vapply(seq_along(pre), function(i) any(is.finite(numeric_values(dat[[pre[i]]])) & is.finite(numeric_values(dat[[post[i]]]))), logical(1))
  tibble(Measure = make.unique(str_to_title(gsub("_", " ", stem(pre[usable])))), Pre = pre[usable], Post = post[usable])
}
nutrition_vars <- function(dat) {
  v <- numeric_like_variables(dat)
  v[grepl("(^|_)(kcal|cal|calories|energy|kj|protein|pro|fat|cho|carb|carbs|carbohydrate|carbohydrates|fiber|fibre|sugar|sodium)(_|$)", v, ignore.case = TRUE) &
      !grepl("knowledge|avoidance|preference|belief|body_fat|question|rating|percentile", v, ignore.case = TRUE)]
}
prepost_catalog <- lapply(study_lookup, prepost_pairs)
nutrition_catalog <- lapply(study_lookup, nutrition_vars)
prepost_catalog <- Filter(function(x) nrow(x) > 0, prepost_catalog)
nutrition_catalog <- Filter(function(x) length(x) > 0, nutrition_catalog)
explorer_studies <- function(catalog) {
  ids <- unique(manifest$study[match(names(catalog), manifest$label)])
  setNames(ids, study_name(ids))[order(study_name(ids))]
}
explorer_datasets <- function(catalog, id) {
  keys <- names(catalog)
  keys <- keys[manifest$study[match(keys, manifest$label)] == id]
  keys <- keys[order(!grepl("intake", manifest$Dataset[match(keys, manifest$label)], ignore.case = TRUE))]
  setNames(keys, manifest$Dataset[match(keys, manifest$label)])
}

all_dataset_variables <- sort(unique(unlist(
  lapply(study_lookup, names),
  use.names = FALSE
)))

app_css <- "

.navbar .dropdown-menu {
  min-width: 250px;
  padding: 6px 0;
  background: #ffffff;
  border: 1px solid #b8d6ea;
  border-radius: 8px;
}
.navbar .dropdown-menu a.rolls-dashboard-link {
  display: block;
  margin: 0 !important;
  padding: 10px 16px !important;
  border: 0 !important;
  border-radius: 0 !important;
  color: #005b8f !important;
  background: #ffffff !important;
  font-size: 15px !important;
  font-weight: 600 !important;
  white-space: normal;
  text-decoration: none;
}
.navbar .dropdown-menu a.rolls-dashboard-link:hover,
.navbar .dropdown-menu a.rolls-dashboard-link:focus {
  background: #eaf4fb !important;
}

body {
  background: #ffffff;
}

.navbar {
  background-color: #eaf4fb !important;
  border-bottom: 1px solid #b8d6ea !important;
  min-height: 64px;
}

.navbar .navbar-brand {
  color: #005b8f !important;
  font-size: 22px !important;
  font-weight: 700 !important;
  padding-top: 18px !important;
  padding-bottom: 18px !important;
}

.navbar .nav-link {
  background-color: #ffffff !important;
  color: #005b8f !important;
  font-size: 17px !important;
  font-weight: 700 !important;
  margin: 8px 4px !important;
  padding: 12px 16px !important;
  border: 1px solid #b8d6ea !important;
  border-radius: 8px !important;
}

.navbar .nav-link:hover,
.navbar .nav-link:focus,
.navbar .nav-item.active .nav-link,
.navbar .nav-link.active {
  background-color: #ffffff !important;
  color: #005b8f !important;
  border-color: #005b8f !important;
  box-shadow: none !important;
}

.well,
.card-like {
  background: #ffffff;
  border: 1px solid #d6e4ef;
  border-radius: 14px;
  padding: 18px;
}

a:focus,
button:focus,
input:focus,
select:focus {
  outline: 3px solid #0072B2 !important;
  outline-offset: 2px;
}

.section-title {
  color: #005b8f;
  font-weight: 700;
  margin-bottom: 16px;
}

.home-hero {
  max-width: 1050px;
  margin: 35px auto 0 auto;
}

.home-photo {
  width: 100%;
  max-width: 310px;
  height: auto;
  border-radius: 12px;
  border: 1px solid #d6e4ef;
  display: block;
  margin: 0 auto 24px auto;
}

.home-copy {
  font-size: 17px;
  line-height: 1.65;
}

.home-link {
  display: inline-block;
  margin-top: 10px;
  font-weight: 700;
}

.home-contact {
  margin-top: 35px;
  padding-top: 20px;
  border-top: 1px solid #d6e4ef;
  font-size: 15px;
  line-height: 1.6;
}
"

rolls_back <- function(id) {
  actionButton(paste0("rolls_back_", id), "← Back",
               class = "rolls-back-button btn-default",
               style = "margin-top: 14px; margin-bottom: 8px;")
}

ui <- navbarPage(
  title = "Adult Portion Size",
  id = "main_navigation",
  header = tags$head(
    tags$style(HTML(app_css)),
    tags$script(HTML("
      $(function() {
        var links = {
          external_collection: 'https://penn-state-rolls-collection.github.io/rolls-data-explorer/',
          external_adult: 'https://penn-state-rolls-collection.github.io/adult-portion-size/',
          external_sensory: 'https://penn-state-rolls-collection.github.io/adult-sss/'
        };
        Object.keys(links).forEach(function(key) {
          var a = document.querySelector('a[data-value=' + key + ']');
          if (!a) return;
          a.removeAttribute('data-toggle');
          a.removeAttribute('data-bs-toggle');
          a.removeAttribute('data-value');
          a.removeAttribute('role');
          a.removeAttribute('aria-controls');
          a.removeAttribute('aria-selected');
          a.removeAttribute('tabindex');
          a.setAttribute('href', links[key]);
          a.setAttribute('target', '_blank');
          a.setAttribute('rel', 'noopener noreferrer');
          a.classList.add('rolls-dashboard-link');
          a.addEventListener('click', function(e) { e.stopPropagation(); });
        });
      });
    ")),
    
    tags$script(
      HTML("
        $(document).on('click', '.study-quality-link', function(e) {
          e.preventDefault();
          var study = $(this).attr('data-study');
          Shiny.setInputValue(
            'study_quality_click',
            {
              study: study,
              nonce: Date.now() + Math.random()
            },
            {priority: 'event'}
          );
        });
      ")
    )
  ),
  
  tabPanel(
    "Home",
    fluidPage(
      rolls_back("home"),
      div(
        class = "home-hero",
        fluidRow(
          column(
            width = 4,
            tags$img(
              src = "Barbara.jpg",
              onerror = "this.onerror=null;this.src='https://raw.githubusercontent.com/penn-state-rolls-collection/rolls-data-explorer/main/app/www/Barbara.jpg';",
              alt = "Barbara J. Rolls",
              class = "home-photo"
            )
          ),
          column(
            width = 8,
            h1(class = "section-title", "Rolls Collection"),
            div(
              class = "home-copy",
              p(
                "The Rolls Collection brings together curated data and documentation ",
                "from studies led by Barbara J. Rolls and the Laboratory for the Study ",
                "of Human Ingestive Behavior. The collection includes information on ",
                "study design, participants, questionnaires, eating behavior, and food intake."
              ),
              h3("Explore the Rolls Collection"),
              tags$ul(
                tags$li(tags$strong(tags$a(href = "https://penn-state-rolls-collection.github.io/rolls-data-explorer/", target = "_blank", rel = "noopener noreferrer", "Collection Overview"), ": "), "Use the Collection Overview to browse studies across the full Rolls Collection, review data quality, and identify available datasets and variables."),
                tags$li(tags$strong("View studies in detail: "),
                        tags$a(href = "https://penn-state-rolls-collection.github.io/adult-portion-size/", target = "_blank", rel = "noopener noreferrer", "Adult Portion Size"),
                        ", Energy Density, Variety, ",
                        tags$a(href = "https://penn-state-rolls-collection.github.io/adult-sss/", target = "_blank", rel = "noopener noreferrer", "Sensory-Specific Satiety"),
                        ", and Child Studies.")
              ),
              tags$a(
                href = "https://scholarsphere.psu.edu/resources/52cfbdb6-d420-4a5c-a85a-4e5aa099e519",
                target = "_blank",
                rel = "noopener noreferrer",
                class = "home-link",
                "View the Rolls Collection in ScholarSphere"
              )
            )
          )
        ),
        div(
          class = "home-contact",
          p(
            tags$strong("Questions about the collection: "),
            tags$a(
              href = "mailto:researchdatastewardshipprogram@PennStateOffice365.onmicrosoft.com",
              "researchdatastewardshipprogram@PennStateOffice365.onmicrosoft.com"
            )
          ),
          p(
            tags$strong("Dashboard curated and maintained by Alaina Pearce: "),
            tags$a(
              href = "mailto:azp271@psu.edu",
              "azp271@psu.edu"
            )
          ),
          p(
            tags$strong("Barbara J. Rolls, Ph.D.: "),
            tags$a(
              href = "mailto:bjr4@psu.edu",
              "bjr4@psu.edu"
            )
          )
        )
      )
    )
  ),
  
  navbarMenu(
    "Dashboards",
    tabPanel("Collection Overview", value = "external_collection"),
    "----",
    tabPanel("Adult Portion Size", value = "external_adult"),
    tabPanel("Sensory-Specific Satiety", value = "external_sensory")
  ),
  
  tabPanel(
    "README",
    fluidPage(
      rolls_back("readme"),
      h2(class = "tab-page-title", "README: Adult Portion Size"),
      p(
        "This dashboard focuses on studies assigned to Adult Portion Size within the Rolls Collection. ",
        "Use this guide to identify relevant studies, assess data completeness, and explore available participant-level data."
      ),
      
      tags$hr(),
      
      h3("How to use the dashboard"),
      p(
        "A useful place to start is the Study Overview tab, which lists the studies assigned to Adult Portion Size. Use its filters to identify studies with the characteristics, ",
        "measures, or questionnaires you are interested in. Click a study name to open the Data Quality tab with that study selected. ",
        "Use Dataset Explorer to identify available variables. Interactive plots are available for datasets containing suitable numeric measurements."
      ),
      
      p("Studies may also appear in other category dashboards. To browse the entire collection, return to the ", tags$a(href = "https://penn-state-rolls-collection.github.io/rolls-data-explorer/", "Collection Overview"), "."),
      h3("Study Overview"),
      p(
        "The Study Overview tab can be searched by study name, dataset, location, year, or DOI. ",
        "The filters can also be used to narrow studies by study methods and sample characteristics, macronutrients, ",
        "demographic variables, and questionnaires or related measures."
      ),
      
      h4("Study methods and sample characteristics"),
      tags$ul(
        tags$li(tags$strong(tags$a(href = "https://penn-state-rolls-collection.github.io/adult-sss/", target = "_blank", rel = "noopener noreferrer", "Sensory-specific satiety"), ": "), "identifies studies involving sensory-specific satiety."),
        tags$li(tags$strong("Preload before measured intake: "), "identifies studies that used a preload before measured intake."),
        tags$li(tags$strong("Energy-density manipulation: "), "identifies studies that manipulated energy density."),
        tags$li(tags$strong(tags$a(href = "https://penn-state-rolls-collection.github.io/adult-portion-size/", target = "_blank", rel = "noopener noreferrer", "Portion-size manipulation"), ": "), "identifies studies that manipulated portion size."),
        tags$li(tags$strong("Volume manipulation: "), "identifies studies that manipulated volume."),
        tags$li(tags$strong("Fat-content manipulation: "), "identifies studies that manipulated fat content."),
        tags$li(tags$strong("Food-form manipulation: "), "identifies studies that manipulated food form."),
        tags$li(tags$strong("Microstructure / coded videos: "), "identifies studies with microstructure or coded-video measures."),
        tags$li(tags$strong("Eating-disorder sample: "), "identifies studies that included an eating-disorder sample."),
        tags$li(tags$strong("Weight-loss sample or intervention: "), "identifies studies with a weight-loss sample or intervention."),
        tags$li(tags$strong("Obesity sample: "), "identifies studies that included an obesity sample."),
        tags$li(tags$strong("Social-context manipulation: "), "identifies studies that manipulated social context.")
      ),
      
      h4("Demographic variables"),
      p(
        "The demographic filters identify studies containing the selected participant characteristics. ",
        "These characteristics include age, sex, race, socioeconomic status, and BMI."
      ),
      
      h4("Macronutrients"),
      p(
        "The macronutrient filter identifies whether a study contains macronutrient information. ",
        "The filter includes carbohydrate, fat, protein, and fiber intake measures."
      ),
      
      h4("Questionnaires and related measures"),
      p(
        "The questionnaire filters identify studies containing the selected questionnaire ",
        "or related measure. These measures assess areas such as eating behavior, mood, ",
        "body image, food-related thoughts, and sensory function."
      ),
      tags$ul(
        tags$li(
          tags$strong("Zung: "),
          "a self-report measure used to assess symptoms related to depression."
        ),
        tags$li(
          tags$strong("EAT (Eating Attitudes Test): "),
          "a questionnaire used to assess attitudes and behaviors associated with disordered eating."
        ),
        tags$li(
          tags$strong("EDI (Eating Disorder Inventory): "),
          "a questionnaire assessing behavioral and psychological characteristics associated with eating disorders."
        ),
        tags$li(
          tags$strong("EI: "),
          "an eating-related questionnaire included in selected studies in the collection."
        ),
        tags$li(
          tags$strong("Beck: "),
          "a self-report measure used to assess symptoms related to depression."
        ),
        tags$li(
          tags$strong("BSQ (Body Shape Questionnaire): "),
          "a questionnaire assessing concerns and feelings related to body shape."
        ),
        tags$li(
          tags$strong("QEWP-R (Questionnaire on Eating and Weight Patterns-Revised): "),
          "a questionnaire used to assess patterns and behaviors related to eating and weight."
        ),
        tags$li(
          tags$strong("DEBQ (Dutch Eating Behavior Questionnaire): "),
          "a questionnaire assessing eating behaviors such as restrained, emotional, and external eating."
        ),
        tags$li(
          tags$strong("PFS (Power of Food Scale): "),
          "a measure of thoughts, feelings, and responses related to the availability and appeal of food."
        ),
        tags$li(
          tags$strong("CFQ: "),
          "a food-related questionnaire included in selected studies in the collection."
        ),
        tags$li(
          tags$strong("UPSIT (University of Pennsylvania Smell Identification Test): "),
          "a standardized measure of odor identification ability."
        )
      ),
      
      tags$hr(),
      
      h3("Data Quality"),
      p(
        "The Data Quality tab summarizes missingness and completeness for a selected Adult Portion Size study. These metrics describe data availability, not scientific validity. ",
        "The study-level table summarizes the study overall and by data group, while the dataset-level table provides ",
        "a separate summary for each individual CSV dataset contributing to the study."
      ),
      tags$ul(
        tags$li(tags$strong("All data: "), "all observed variables included in the study."),
        tags$li(tags$strong("Demographic data: "), "participant characteristics such as age, sex, race, BMI, and related demographic measures when available."),
        tags$li(tags$strong("Measured intake: "), "directly measured consumption, such as grams or kcal."),
        tags$li(tags$strong("Macronutrient intake: "), "protein, fat, carbohydrate, and related nutrient measures."),
        tags$li(tags$strong("Questionnaire data: "), "questionnaire, rating, preference, and related self-report measures.")
      ),
      p(
        "The tables report the number of observed variables, total data points, total missing values, overall missingness, ",
        "participant-level missingness, complete cases, and the number of participants who are at least 85% complete."
      ),
      
      tags$hr(),
      
      h3("Dataset Explorer"),
      p(
        "The Dataset Explorer can be used in two ways. Browse a dataset by selecting a study and dataset to view its variables ",
        "and completeness, or search for a variable to see assigned Adult Portion Size studies and datasets where that variable appears."
      ),
      
      if (length(study_lookup)) h3("Variable Explorer"),
      if (length(study_lookup)) p(
        "The Variable Explorer is used to examine a numeric variable within a selected dataset. ",
        "It displays the variable distribution and a summary by condition."
      ),
      
      if (length(prepost_catalog)) h3("Pre/Post Explorer"),
      if (length(study_lookup)) p(
        "The Pre/Post Explorer compares paired pre- and post-measurements. ",
        "Select a measure to view the distribution of changes and summary statistics by condition."
      ),
      
      if (length(nutrition_catalog)) h3("Nutrition Explorer"),
      if (length(study_lookup)) p(
        "The Nutrition Explorer summarizes nutrient and energy measurements within selected datasets. ",
        "Select nutrition variables or a food-related variable group to view descriptive summaries."
      ),
      
      tags$hr(),
      
      h3("Recommended navigation"),
      tags$ol(
        tags$li("Use Study Overview to identify adult portion-size studies that match your interests."),
        tags$li("Click a study name to review its Data Quality information."),
        tags$li("Use Dataset Explorer to identify datasets and variables."),
        tags$li("Use Variable Explorer to examine distributions of available numeric measures.")
      ),
      
      p(
        "Not every study contains every type of measure, questionnaire, demographic variable, or dataset. ",
        "The available options therefore differ across studies."
      )
    )
  ),
  
  tabPanel(
    "Study Overview",
    fluidPage(
      rolls_back("study_overview"),
      sidebarLayout(
        sidebarPanel(
          h4("Find studies"),
          textInput(
            inputId = "overview_search",
            label = "Search studies:",
            placeholder = "Study name, dataset, location, year, or DOI"
          ),
          checkboxGroupInput(
            inputId = "overview_methods",
            label = "Study methods and sample characteristics:",
            choices = study_method_choices
          ),
          radioButtons(
            inputId = "overview_nutrients",
            label = "Macronutrients assessed:",
            choices = c(
              "Show all" = "all",
              "Yes" = "yes",
              "No" = "no"
            ),
            selected = "all"
          ),
          checkboxGroupInput(
            inputId = "overview_demographics",
            label = "Demographic variables present:",
            choices = demographic_choices
          ),
          checkboxGroupInput(
            inputId = "overview_questionnaires",
            label = "Questionnaires and related measures:",
            choices = questionnaire_choices
          ),
          actionButton(
            inputId = "clear_overview_filters",
            label = "Clear filters",
            class = "btn-default"
          )
        ),
        mainPanel(
          h2(class = "tab-page-title", "Study Overview"),
          p(
            "Click a study name in the table below to open the Data Quality tab ",
            "with that study automatically selected."
          ),
          DTOutput("study_overview_table")
        )
      )
    )
  ),
  
  tabPanel(
    "Data Quality",
    value = "data_quality",
    fluidPage(
      rolls_back("data_quality"),
      h3(class = "section-title", "Data Quality by Study"),
      p(
        "Select a study to view study-level missingness and completeness metrics, ",
        "followed by a breakdown for the individual datasets that contribute to that study."
      ),
      wellPanel(
        selectizeInput(
          inputId = "quality_study",
          label = "Choose a study:",
          choices = data_quality_study_choices,
          selected = if (length(data_quality_study_choices) > 0) {
            data_quality_study_choices[1]
          } else {
            character(0)
          }
        )
      ),
      h4("Study-level summary"),
      p(
        "This table summarizes data availability and missingness across the selected study. ",
        "The All data row describes the study overall, while the remaining rows summarize specific types of variables available in the curated data."
      ),
      DTOutput("data_quality"),
      tags$div(
        class = "card-like",
        style = "margin-top: 18px;",
        tags$strong("Data groups"),
        tags$ul(
          tags$li(tags$strong("All data: "), "all observed variables included in the study."),
          tags$li(tags$strong("Demographic data: "), "participant characteristics such as age, sex, race, BMI, and related demographic measures when available."),
          tags$li(tags$strong("Measured intake: "), "directly measured consumption, such as grams or kcal."),
          tags$li(tags$strong("Macronutrient intake: "), "protein, fat, carbohydrate, and related nutrient measures."),
          tags$li(tags$strong("Questionnaire data: "), "questionnaire, rating, preference, and related self-report measures.")
        )
      ),
      uiOutput("macro_status"),
      tags$hr(),
      h4("Dataset-level detail"),
      p(
        "Each row represents one individual CSV dataset within the selected study. ",
        "The table summarizes the variables and observations available in that dataset, including overall missingness and participant-level completeness. ",
        "Variables that are 100% empty within a dataset are excluded from the missingness denominator."
      ),
      DTOutput("dataset_data_quality")
    )
  ),
  
  tabPanel(
    "Dataset Explorer",
    fluidPage(
      rolls_back("dataset_explorer"),
      h2(class = "tab-page-title", "Dataset Explorer"),
      p(
        "Explore the variables available across the Rolls Collection. Browse variables within a specific study and dataset, ",
        "or search for a variable to see where it appears across studies."
      ),
      wellPanel(
        tags$strong("On this page"),
        tags$br(),
        tags$a(href = "#browse-dataset", "Browse a dataset"),
        tags$span("  |  "),
        tags$a(href = "#find-variable", "Find a variable across studies")
      ),
      tags$div(
        id = "browse-dataset",
        style = "scroll-margin-top: 20px;",
        h3(
          style = "font-weight: 700; margin-top: 28px;",
          "Browse a dataset"
        )
      ),
      p(
        "Select a study and dataset to view its variables and variable-level completeness."
      ),
      fluidRow(
        column(
          width = 5,
          selectizeInput(
            inputId = "directory_study",
            label = "Choose a study:",
            choices = dataset_explorer_study_choices,
            selected = dataset_explorer_study_choices[1]
          )
        ),
        column(
          width = 7,
          selectizeInput(
            inputId = "directory_dataset",
            label = "Choose a dataset:",
            choices = character(0)
          )
        )
      ),
      DTOutput("variables_for_dataset"),
      tags$hr(),
      tags$div(
        id = "find-variable",
        style = "scroll-margin-top: 20px;",
        h3(
          style = "font-weight: 700; margin-top: 28px;",
          "Find a variable across studies"
        )
      ),
      p(
        "Select a variable to see every study and dataset in the collection where that variable appears."
      ),
      selectizeInput(
        inputId = "directory_variable",
        label = "Choose a variable:",
        choices = dataset_explorer_variable_choices,
        selected = dataset_explorer_variable_choices[1],
        multiple = FALSE,
        options = list(placeholder = "Search for a variable")
      ),
      DTOutput("datasets_for_variable")
    )
  ),
  
  tabPanel(
    "Variable Explorer",
    fluidPage(
      rolls_back("variable_explorer"),
      h2(class = "tab-page-title", "Variable Explorer"),
      p(
        "Use this tab to examine numeric distributions and categorical frequencies within a selected dataset. ",
        "Choose a study, dataset, and variable to view its distribution and a summary by condition."
      ),
      sidebarLayout(
        sidebarPanel(
          selectizeInput(
            inputId = "explorer_study",
            label = "Choose a study:",
            choices = explorer_studies(study_lookup),
            options = list(placeholder = "Search for a study")
          ),
          selectizeInput(
            inputId = "explorer_dataset",
            label = "Choose a dataset:",
            choices = character(0),
            options = list(placeholder = "Search for a dataset")
          ),
          selectizeInput(
            inputId = "selected_variable",
            label = "Choose a variable:",
            choices = character(0),
            options = list(placeholder = "Search for a variable")
          ),
          selectizeInput("explorer_condition", "Group by condition:", character(0))
        ),
        mainPanel(
          textOutput("variable_definition"),
          plotOutput("selected_variable_plot", height = "520px"),
          h3("Summary by condition"),
          DTOutput("selected_variable_summary")
        )
      )
    )
  ),
  
  tabPanel(
    "Pre/Post Explorer",
    fluidPage(
      rolls_back("pre_post_explorer"),
      h2(class = "tab-page-title", "Pre/Post Explorer"),
      p("Explore changes between paired pre- and post-measurements within a dataset. Changes are calculated as post minus pre in the original measurement units."),
      sidebarLayout(sidebarPanel(
        selectizeInput("pp_study", "Choose a study:", explorer_studies(prepost_catalog)),
        selectizeInput("pp_dataset", "Choose a dataset:", character(0)),
        selectizeInput("prepost_measure", "Choose a pre/post rating:", character(0))
      ), mainPanel(textOutput("pp_columns"), plotOutput("prepost_plot", height = "520px"),
                   h3("Change by condition"), DTOutput("prepost_summary")))
    )
  ),
  tabPanel(
    "Nutrition Explorer",
    fluidPage(
      rolls_back("nutrition_explorer"),
      h2(class = "tab-page-title", "Nutrition Explorer"),
      p("Explore nutrient and energy measurements within a selected dataset. Values are summarized in their original units, with intake and composition kept separate."),
      sidebarLayout(sidebarPanel(
        selectizeInput("nut_study", "Choose a study:", explorer_studies(nutrition_catalog)),
        selectizeInput("nut_dataset", "Choose a dataset:", character(0)),
        selectizeInput("nut_condition", "Group by condition:", character(0))
      ), mainPanel(wellPanel(tags$a(href = "#by-food", "By food"), " | ", tags$a(href = "#by-nutrient", "By nutrient")),
                   tags$div(id = "by-food", h3("By food"), selectizeInput("selected_food", "Choose food or prefix:", character(0)), DTOutput("food_summary")),
                   tags$div(id = "by-nutrient", h3("By nutrient"), selectizeInput("nutrition_variables", "Choose nutrient or suffix:", character(0)), DTOutput("nutrition_summary"))))
    )
  )
)

server <- function(input, output, session) {
  
  back_history <- reactiveVal(character())
  back_current <- reactiveVal(NULL)
  back_target <- reactiveVal(NULL)
  observeEvent(input$main_navigation, {
    next_tab <- input$main_navigation
    old_tab <- isolate(back_current())
    if (identical(next_tab, old_tab)) return()
    if (identical(next_tab, isolate(back_target()))) {
      back_target(NULL)
    } else if (!is.null(old_tab)) {
      back_history(c(isolate(back_history()), old_tab))
    }
    back_current(next_tab)
  }, ignoreNULL = TRUE)
  go_back <- function() {
    history <- isolate(back_history())
    if (length(history)) {
      destination <- tail(history, 1)
      back_history(head(history, -1))
    } else if (!identical(isolate(input$main_navigation), "Home")) {
      destination <- "Home"
    } else {
      return()
    }
    back_target(destination)
    updateNavbarPage(session, "main_navigation", selected = destination)
  }
  observeEvent(input$rolls_back_home, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_readme, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_study_overview, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_data_quality, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_dataset_explorer, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_variable_explorer, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_pre_post_explorer, go_back(), ignoreInit = TRUE)
  observeEvent(input$rolls_back_nutrition_explorer, go_back(), ignoreInit = TRUE)
  
  
  session$onFlushed(function() {
    
    if (!length(study_lookup)) hideTab("main_navigation", "Variable Explorer", session = session)
  }, once = TRUE)
  
  # Keep the selected dashboard tab in the URL for shareable direct links.
  # The Data Quality tab uses its existing internal value, "data_quality".
  tab_urls <- c(
    "Home" = "home",
    "README" = "readme",
    "Study Overview" = "study-overview",
    "data_quality" = "data-quality",
    "Dataset Explorer" = "dataset-explorer",
    "Variable Explorer" = "variable-explorer",
    "Pre/Post Explorer" = "pre-post-explorer",
    "Nutrition Explorer" = "nutrition-explorer"
  )
  
  # Load the correct tab when a bookmarked URL is opened, including Back/Forward.
  observeEvent(session$clientData$url_search, {
    query <- shiny::parseQueryString(session$clientData$url_search)
    requested <- query[["tab"]]
    if (is.null(requested) || length(requested) != 1) return()
    target <- names(tab_urls)[match(requested, unname(tab_urls))]
    if (length(target) == 1 && !is.na(target) &&
        !identical(isolate(input$main_navigation), target)) {
      updateNavbarPage(session, "main_navigation", selected = target)
    }
  }, ignoreInit = FALSE)
  
  # Change the browser URL whenever a user changes tabs.
  observeEvent(input$main_navigation, {
    selected <- input$main_navigation
    if (is.null(selected) || !(selected %in% names(tab_urls))) return()
    desired <- tab_urls[[selected]]
    current <- shiny::parseQueryString(session$clientData$url_search)[["tab"]]
    if (!identical(current, desired)) {
      updateQueryString(paste0("?tab=", desired), mode = "push", session = session)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$study_quality_click, {
    req(input$study_quality_click$study)
    
    clicked_study <- input$study_quality_click$study
    
    normalize_study_name <- function(x) {
      x <- tolower(x)
      x <- gsub("^[0-9]{4}\\s+", "", x)
      x <- gsub("[^a-z0-9]", "", x)
      x
    }
    
    clicked_normalized <- normalize_study_name(study_name(clicked_study))
    choice_normalized <- vapply(
      data_quality_study_choices,
      normalize_study_name,
      character(1)
    )
    
    matched_index <- match(clicked_normalized, choice_normalized)
    if (is.na(matched_index)) {
      showNotification("Data Quality is not available for this study.", type = "warning")
      return()
    }
    matched_study <- data_quality_study_choices[matched_index]
    
    cat(
      "Clicked:", clicked_study,
      "\nMatched Data Quality study:", matched_study,
      "\n\n"
    )
    
    updateSelectizeInput(
      session = session,
      inputId = "quality_study",
      choices = data_quality_study_choices,
      selected = matched_study
    )
    
    updateNavbarPage(
      session = session,
      inputId = "main_navigation",
      selected = "data_quality"
    )
  }, ignoreInit = TRUE)
  
  
  
  
  observeEvent(input$clear_overview_filters, {
    updateTextInput(session, "overview_search", value = "")
    updateCheckboxGroupInput(session, "overview_methods", selected = character(0))
    updateRadioButtons(session, "overview_nutrients", selected = "all")
    updateCheckboxGroupInput(session, "overview_demographics", selected = character(0))
    updateCheckboxGroupInput(session, "overview_questionnaires", selected = character(0))
  })
  
  overview_filtered <- reactive({
    dat <- overview
    
    search_text <- str_trim(if (is.null(input$overview_search)) "" else input$overview_search)
    if (nzchar(search_text)) {
      searchable_columns <- intersect(
        c("study", "study_display", "dataset", "citation", "location", "year", "sample_age",
          "sample_sex", "description", "related_publications", "pub_doi"),
        names(dat)
      )
      search_matches <- Reduce(
        `|`,
        lapply(searchable_columns, function(column_name) {
          str_detect(
            coalesce(as.character(dat[[column_name]]), ""),
            regex(search_text, ignore_case = TRUE)
          )
        })
      )
      dat <- dat[search_matches, , drop = FALSE]
    }
    
    selected_characteristics <- c(
      input$overview_methods,
      input$overview_demographics,
      input$overview_questionnaires
    )
    selected_characteristics <- selected_characteristics[
      selected_characteristics %in% names(dat)
    ]
    
    # Retain rows marked 1 for every selected characteristic. Users can select
    # multiple items within a section or combine selections across sections.
    if (length(selected_characteristics) > 0) {
      characteristic_matches <- as.data.frame(
        lapply(dat[selected_characteristics], positive_flag),
        check.names = FALSE
      )
      keep <- rowSums(characteristic_matches, na.rm = TRUE) ==
        length(selected_characteristics)
      dat <- dat[keep, , drop = FALSE]
    }
    
    if (!is.null(input$overview_nutrients) &&
        input$overview_nutrients != "all" &&
        length(nutrient_columns) > 0) {
      nutrient_matches <- as.data.frame(
        lapply(dat[nutrient_columns], positive_flag),
        check.names = FALSE
      )
      any_nutrient_assessed <- rowSums(nutrient_matches, na.rm = TRUE) > 0
      
      if (input$overview_nutrients == "yes") {
        dat <- dat[any_nutrient_assessed, , drop = FALSE]
      } else if (input$overview_nutrients == "no") {
        dat <- dat[!any_nutrient_assessed, , drop = FALSE]
      }
    }
    
    dat
  })
  
  output$study_overview_table <- renderDT({
    table_data <- overview_filtered() %>%
      transmute(
        Study = paste0(
          '<a href="#" class="study-quality-link" data-study="',
          htmltools::htmlEscape(study, attribute = TRUE),
          '">',
          htmltools::htmlEscape(study_display),
          '</a>'
        ),
        Dataset = dataset_display,
        `Physical data` = ifelse(study %in% manifest$study[manifest$label %in% names(study_lookup)], "Available", "Not available"),
        `Sample size` = sample_size,
        `Sample age` = sample_age,
        `Sample sex` = sample_sex,
        Location = location,
        Year = year,
        `Publication DOI` = mapply(
          format_doi_links,
          pub_doi,
          study,
          USE.NAMES = FALSE
        )
      )
    
    datatable(
      table_data,
      escape = FALSE,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  observeEvent(input$explorer_study, {
    choices <- explorer_datasets(study_lookup, input$explorer_study)
    updateSelectizeInput(session, "explorer_dataset", choices = choices,
                         selected = if (length(choices)) unname(choices[1]) else character(0))
  }, ignoreInit = FALSE)
  
  selected_explorer_data <- reactive({
    req(input$explorer_study, input$explorer_dataset)
    req(input$explorer_dataset %in% unname(explorer_datasets(study_lookup, input$explorer_study)))
    dat <- study_lookup[[input$explorer_dataset]]
    add_intake_membership(dat, input$explorer_dataset, input$explorer_study, study_lookup, manifest)
  })
  observeEvent(selected_explorer_data(), {
    dat <- selected_explorer_data()
    vars <- setdiff(names(dat), c("id", "session", "visit", "run"))
    vars <- vars[order(!grepl("intake|_(g|kcal|cal)$", vars, ignore.case = TRUE), vars)]
    updateSelectizeInput(session, "selected_variable", choices = vars, selected = head(vars, 1))
    choices <- condition_choices(dat)
    updateSelectizeInput(session, "explorer_condition", choices = c(choices, "All observations" = "__all__"), selected = if (length(choices)) unname(choices[1]) else "__all__")
  }, ignoreInit = FALSE)
  variable_group <- reactive({
    dat <- selected_explorer_data(); v <- input$explorer_condition
    if (is.null(v) || v == "__all__" || !v %in% names(dat)) return(list(values = rep("All observations", nrow(dat)), title = "Condition"))
    list(values = as.character(dat[[v]]), title = condition_name(dat, v))
  })
  output$variable_definition <- renderText({
    dat <- selected_explorer_data(); req(input$selected_variable)
    for (entry in attr(dat, "dictionary")) if (identical(entry$name, input$selected_variable)) return(paste(entry$description, if (length(entry$unitText)) paste0(" (", entry$unitText, ")") else ""))
    if (grepl("sss|(^|_)(dif|diff|change)(_|$)", input$selected_variable, ignore.case = TRUE) || grepl("sss", input$explorer_dataset, ignore.case = TRUE)) return("Recorded study measure; calculation and direction are study-specific.")
    ""
  })
  observeEvent(input$directory_study, {
    req(input$directory_study)
    
    dataset_choices <- variable_completeness %>%
      filter(study_display == input$directory_study) %>%
      distinct(Dataset) %>%
      arrange(Dataset) %>%
      pull(Dataset)
    
    dataset_choices_with_all <- c(
      "All datasets for this study",
      dataset_choices
    )
    
    updateSelectizeInput(
      session,
      "directory_dataset",
      choices = dataset_choices_with_all,
      selected = "All datasets for this study"
    )
  }, ignoreInit = FALSE)
  
  output$variables_for_dataset <- renderDT({
    req(input$directory_study, input$directory_dataset)
    
    result <- variable_completeness %>%
      filter(
        study_display == input$directory_study
      )
    
    if (input$directory_dataset != "All datasets for this study") {
      result <- result %>%
        filter(
          Dataset == input$directory_dataset
        )
    }
    
    result <- result %>%
      transmute(
        Dataset,
        Variable,
        Type,
        `Complete observations`,
        `Total observations`,
        `% complete`
      ) %>%
      arrange(Dataset, Variable)
    
    datatable(
      result,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE)
    ) %>%
      formatRound(columns = "% complete", digits = 2)
  })
  
  output$datasets_for_variable <- renderDT({
    req(input$directory_variable)
    
    result <- variable_completeness %>%
      filter(Variable == input$directory_variable) %>%
      transmute(
        Study = study_display,
        Dataset,
        Type,
        `Complete observations`,
        `Total observations`,
        `% complete`
      ) %>%
      arrange(Study, Dataset)
    
    datatable(
      result,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE)
    ) %>%
      formatRound(columns = "% complete", digits = 2)
  })
  
  variable_values <- reactive({
    dat <- selected_explorer_data(); req(input$selected_variable %in% names(dat)); g <- variable_group()
    x <- dat[[input$selected_variable]]
    categorical <- is.factor(x) || input$selected_variable %in% condition_candidates(dat) || !input$selected_variable %in% numeric_like_variables(dat)
    list(data = tibble(Group = g$values, Value = if (categorical) as.character(x) else numeric_values(x)), categorical = categorical, title = g$title)
  })
  output$selected_variable_plot <- renderPlot({
    v <- variable_values(); dat <- v$data %>% filter(!is.na(Group), !is.na(Value))
    validate(need(nrow(dat), "No available observations."))
    if (v$categorical) {
      ggplot(dat, aes(x = Value, fill = Group)) + geom_bar(position = "dodge") + coord_flip() +
        labs(x = input$selected_variable, y = "Observations", fill = v$title) + plot_theme
    } else {
      ggplot(dat, aes(x = Value, y = Group, fill = Group)) +
        geom_violin(data = dat %>% group_by(Group) %>% filter(n() >= 2) %>% ungroup(), orientation = "y", alpha = .45) +
        geom_point(position = position_jitter(width = 0, height = .12), alpha = .7) +
        scale_fill_manual(values = setNames(rep(c(blue, orange, sky_blue, bluish_green), length.out = length(unique(dat$Group))), unique(dat$Group))) +
        labs(x = input$selected_variable, y = v$title) + plot_theme + theme(legend.position = "none")
    }
  })
  output$selected_variable_summary <- renderDT({
    v <- variable_values(); dat <- v$data
    if (v$categorical) {
      result <- dat %>% filter(!is.na(Group), !is.na(Value)) %>% count(Group, Value, name = "Count") %>% group_by(Group) %>% mutate(Percent = round(100 * Count / sum(Count), 2)) %>% ungroup()
    } else {
      result <- dat %>% group_by(Group) %>% summarise(n = sum(!is.na(Value)), Mean = round(safe_stat(Value, mean), 2), Median = round(safe_stat(Value, median), 2), SD = round(safe_stat(Value, sd), 2), Min = round(safe_stat(Value, min), 2), Max = round(safe_stat(Value, max), 2), Missing = sum(is.na(Value)), .groups = "drop")
    }
    names(result)[names(result) == "Group"] <- v$title
    datatable(result, rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })
  observeEvent(input$pp_study, {
    updateSelectizeInput(session, "pp_dataset", choices = explorer_datasets(prepost_catalog, input$pp_study))
  })
  observeEvent(input$pp_dataset, {
    updateSelectizeInput(session, "prepost_measure", choices = prepost_catalog[[input$pp_dataset]]$Measure)
  })
  pp_pair <- reactive({
    validate(need(length(prepost_catalog), "No eligible pre/post datasets found."))
    req(input$pp_dataset, input$prepost_measure)
    req(input$pp_dataset %in% names(explorer_datasets(prepost_catalog, input$pp_study)) | input$pp_dataset %in% unname(explorer_datasets(prepost_catalog, input$pp_study)))
    pairs <- prepost_catalog[[input$pp_dataset]]
    req(input$prepost_measure %in% pairs$Measure)
    pairs[pairs$Measure == input$prepost_measure, , drop = FALSE]
  })
  output$pp_columns <- renderText({
    p <- pp_pair(); paste("Original columns:", p$Pre, "and", p$Post)
  })
  pp_data <- reactive({
    p <- pp_pair(); dat <- explorer_group(study_lookup[[input$pp_dataset]])
    pre <- numeric_values(dat[[p$Pre]]); post <- numeric_values(dat[[p$Post]])
    tibble(cond_label = dat$cond_label, Pre = pre, Post = post, Change = post - pre) %>%
      filter(is.finite(Pre), is.finite(Post), is.finite(Change))
  })
  output$prepost_plot <- renderPlot({
    dat <- pp_data() %>% filter(!is.na(cond_label)) %>%
      mutate(cond_label = as.character(cond_label))
    validate(need(nrow(dat) > 0, "No paired numeric observations are available for this selection."))
    violin_data <- dat %>% group_by(cond_label) %>%
      filter(n() >= 2) %>% ungroup()
    groups <- unique(dat$cond_label)
    ggplot(dat, aes(x = Change, y = cond_label, fill = cond_label)) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
      geom_violin(data = violin_data, trim = FALSE, alpha = 0.45,
                  color = "gray35", orientation = "y") +
      geom_point(position = position_jitter(width = 0, height = 0.12),
                 size = 2, alpha = 0.70) +
      scale_fill_manual(values = setNames(
        rep(c(blue, orange, sky_blue, bluish_green), length.out = length(groups)),
        groups
      )) +
      labs(title = paste(input$prepost_measure, "post minus pre"),
           x = "Change (original units)", y = NULL,
           subtitle = "Each point represents one complete dataset row; dashed line indicates no change.") +
      plot_theme + theme(legend.position = "none")
  })
  output$prepost_summary <- renderDT({
    result <- pp_data() %>% group_by(cond_label) %>% summarise(
      n_pairs = n(), Mean_Pre = round(mean(Pre), 2), Mean_Post = round(mean(Post), 2),
      Mean_Change = round(mean(Change), 2), Median_Change = round(median(Change), 2),
      SD_Change = round(sd(Change), 2), .groups = "drop")
    names(result)[1] <- attr(explorer_group(study_lookup[[input$pp_dataset]]), "condition_title")
    datatable(result, rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })
  food_prefix <- function(v) sub("_(kcal|cal|calories|energy|kj|protein|pro|fat|cho|carb|carbs|carbohydrate|carbohydrates|fiber|fibre|sugar|sodium)(_[a-z]+)?$", "", v, ignore.case = TRUE)
  nutrient_suffix <- function(v) {
    prefix <- food_prefix(v); ifelse(prefix == v, v, substring(v, nchar(prefix) + 2L))
  }
  observeEvent(input$nut_study, {
    updateSelectizeInput(session, "nut_dataset", choices = explorer_datasets(nutrition_catalog, input$nut_study))
  })
  observeEvent(input$nut_dataset, {
    v <- nutrition_catalog[[input$nut_dataset]]
    updateSelectizeInput(session, "nutrition_variables", choices = sort(unique(nutrient_suffix(v))))
    updateSelectizeInput(session, "nut_condition", choices = condition_choices(study_lookup[[input$nut_dataset]]))
    updateSelectizeInput(session, "selected_food", choices = sort(unique(food_prefix(v))))
  })
  nut_data <- reactive({
    validate(need(length(nutrition_catalog), "No eligible nutrition datasets found."))
    req(input$nut_dataset, input$nut_study)
    req(input$nut_dataset %in% unname(explorer_datasets(nutrition_catalog, input$nut_study)))
    dat <- explorer_group(study_lookup[[input$nut_dataset]], input$nut_condition)
    dat %>% mutate(across(all_of(nutrition_catalog[[input$nut_dataset]]), numeric_values))
  })
  output$nutrition_summary <- renderDT({
    dat <- nut_data(); v <- nutrition_catalog[[input$nut_dataset]]; v <- v[nutrient_suffix(v) %in% input$nutrition_variables]
    validate(need(length(v), "Select at least one nutrition variable."))
    result <- summary_by_variable(dat, v); names(result)[names(result) == "cond_label"] <- attr(dat, "condition_title")
    datatable(result, rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE))
  })
  output$food_summary <- renderDT({
    dat <- nut_data(); req(input$selected_food)
    v <- nutrition_catalog[[input$nut_dataset]]; v <- v[food_prefix(v) == input$selected_food]
    validate(need(length(v), "Select an available food or prefix."))
    result <- summary_by_variable(dat, v); names(result)[names(result) == "cond_label"] <- attr(dat, "condition_title")
    datatable(result, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  quality_selected <- reactive({
    req(input$quality_study)
    
    data_quality %>%
      filter(
        study_display == input$quality_study
      )
  })
  
  dataset_quality_selected <- reactive({
    req(input$quality_study)
    
    dataset_data_quality %>%
      filter(
        study_display == input$quality_study
      )
  })
  
  output$data_quality <- renderDT({
    quality_table <- quality_selected() %>%
      arrange(`Data group`) %>%
      transmute(
        `Data group` = as.character(`Data group`),
        `# variables observed` = if_else(
          is.na(`# variables observed`), "NA", format(round(`# variables observed`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total data points` = if_else(
          is.na(`Total data points`), "NA", format(round(`Total data points`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total missing` = if_else(
          is.na(`Total missing`), "NA", format(round(`Total missing`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `% missing overall` = if_else(
          is.na(`% missing overall`),
          "NA",
          paste0(sprintf("%.2f", `% missing overall`), "%")
        ),
        `Mean % missing by participant` = if_else(
          is.na(`Mean % missing by participant`),
          "NA",
          paste0(sprintf("%.2f", `Mean % missing by participant`), "%")
        ),
        `Range of % missing by participant` = if_else(
          is.na(`Range of % missing by participant`) |
            !nzchar(str_trim(as.character(`Range of % missing by participant`))),
          "NA",
          as.character(`Range of % missing by participant`)
        ),
        `# complete cases` = if_else(
          is.na(`# complete cases`), "NA", format(round(`# complete cases`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `# participants ≥85% complete` = if_else(
          is.na(`# participants ≥85% complete`),
          "NA",
          format(round(`# participants ≥85% complete`), big.mark = ",", scientific = FALSE, trim = TRUE)
        )
      )
    
    datatable(
      quality_table,
      rownames = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  output$dataset_data_quality <- renderDT({
    dataset_quality_table <- dataset_quality_selected() %>%
      arrange(Dataset) %>%
      transmute(
        Dataset,
        `# variables observed` = if_else(
          is.na(`# variables observed`), "NA", format(round(`# variables observed`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total data points` = if_else(
          is.na(`Total data points`), "NA", format(round(`Total data points`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `Total missing` = if_else(
          is.na(`Total missing`), "NA", format(round(`Total missing`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `% missing overall` = if_else(
          is.na(`% missing overall`),
          "NA",
          paste0(sprintf("%.2f", `% missing overall`), "%")
        ),
        `% data present` = if_else(
          is.na(`% data present`),
          "NA",
          paste0(sprintf("%.2f", `% data present`), "%")
        ),
        `Mean % missing by participant` = if_else(
          is.na(`Mean % missing by participant`),
          "NA",
          paste0(sprintf("%.2f", `Mean % missing by participant`), "%")
        ),
        `Range of % missing by participant` = if_else(
          is.na(`Range of % missing by participant`) |
            !nzchar(str_trim(as.character(`Range of % missing by participant`))),
          "NA",
          as.character(`Range of % missing by participant`)
        ),
        `# complete cases` = if_else(
          is.na(`# complete cases`), "NA", format(round(`# complete cases`), big.mark = ",", scientific = FALSE, trim = TRUE)
        ),
        `# participants ≥85% complete` = if_else(
          is.na(`# participants ≥85% complete`),
          "NA",
          format(round(`# participants ≥85% complete`), big.mark = ",", scientific = FALSE, trim = TRUE)
        )
      )
    
    datatable(
      dataset_quality_table,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })
  
  output$macro_status <- renderUI({
    status <- quality_selected() %>%
      pull(`Intake macros computed`) %>%
      na.omit() %>%
      unique()
    
    if (length(status) == 0) {
      status <- "NA"
    } else {
      status <- status[1]
    }
    
    tags$div(
      class = "card-like",
      style = "margin-top: 18px;",
      tags$strong("Intake macros computed: "),
      status
    )
  })
}

shinyApp(ui = ui, server = server)



