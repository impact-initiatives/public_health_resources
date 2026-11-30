# test_demo.R - simple walk-through of the phr pipeline.
# Run from the project root, line by line (recommended) or with source().

pkgload::load_all()                         # same as devtools::load_all()
set.seed(1)

# 0. Choose the data ---------------------------------------------------------
use_drc <- TRUE   # TRUE = real DRC MSNA 2026 file, FALSE = synthetic data

# Column names (only used when use_drc = TRUE).
# Check them with names(hh_df), names(roster_df), names(deaths_df) and adjust.
drc_file        <- "REACH_DRC2603_Dataset_MSNA_2026.xlsx"
hh_uuid_col     <- "uuid"               # household id in the hh sheet
roster_id_col   <- "person_id"          # person id in the roster sheet
roster_hh_col   <- "_submission__uuid"  # household id in the roster sheet
deaths_id_col   <- "index"              # death id in the died sheet (as in test_drc_dataset.R)
deaths_hh_col   <- "_submission__uuid"  # household id in the died sheet
recall_date     <- "2026-01-01"

# 1. Load the data -----------------------------------------------------------
if (use_drc) {
  hh_df <- readxl::read_xlsx(drc_file, sheet = "hh clean data") |>
    dplyr::mutate(
      today = phrutils::phr_convert_date(today),
      start = phrutils::phr_convert_datetime(start),
      end   = phrutils::phr_convert_datetime(end)
    )
  roster_df <- readxl::read_xlsx(drc_file, sheet = "demo clean data") |>
    dplyr::mutate(ind_gender = dplyr::case_when(
      ind_gender == "male" ~ "m", ind_gender == "female" ~ "f", TRUE ~ NA_character_
    ))
  deaths_df <- readxl::read_xlsx(drc_file, sheet = "died clean data") |>
    dplyr::mutate(sex_died = dplyr::if_else(sex_died %in% c("m", "f"), sex_died, NA_character_))
} else {
  source("dev/generate_household_samples.R")
  hh_df     <- generate_household_dataset(n = 200)
  roster_df <- generate_hh_roster_dataset(hh_df)
  deaths_df <- generate_died_member_dataset(hh_df)
  hh_uuid_col <- "uuid"; roster_id_col <- "person_id"; roster_hh_col <- "hh_uuid"
  deaths_id_col <- "death_id"; deaths_hh_col <- "hh_uuid"; recall_date <- "2022-01-01"
}

# Look at the columns before going on (fix the names above if needed)
names(hh_df); names(roster_df); names(deaths_df)

# 2. Create data objects ----------------------------------------------------
household <- HouseholdData$new(data = hh_df, dataset_name = "Household", uuid = hh_uuid_col)
roster    <- IndividualData$new(data = roster_df, dataset_name = "Roster",
                                uuid = roster_id_col, hh_uuid = roster_hh_col)
deaths    <- DeathIndividualData$new(data = deaths_df, dataset_name = "Deaths",
                                     recall_date = recall_date,
                                     uuid = deaths_id_col, hh_uuid = deaths_hh_col)

# Link the individual datasets to the household (household uuid -> hh_uuid)
household$add_linked_dataset("roster", roster, by_self_role = "uuid", by_other_role = "hh_uuid")
household$add_linked_dataset("deaths", deaths, by_self_role = "uuid", by_other_role = "hh_uuid")
household$summary()

# 3. Standardise and check the variable mapping -----------------------------
household$standardize()
household$data_diagnose(stage = "standardized")
View(household$get("..data_diagnostics"))       # which roles were mapped / missing

# (Optional, slow) cleaning. If you skip it, use stage = "standardized" below.
# household$generate_cleaning_log(stage = "standardized", overwrite = TRUE)
# household$clean()
stage <- "standardized"

# 4. Analytics: try one type at a time --------------------------------------
# Types: "general", "fsl", "wash", "health", "mortality"
an <- household$generate_data_analytics(stage = stage, type = "mortality")

an$analysis_diagnose()                                  # plan vs data: missing vars?
View(an$get("..analysis_plan_issues_log"))
View(an$get("..data_analysis_plan")$get("..log_df"))    # the plan that will run

an$run_analysis()
res <- an$get("..analysis_results")
names(res)                       # mortality: one entry per dataset (main / roster / deaths)
View(res$roster$survey_design)   # weighted results   (for fsl/wash: res$survey_design)
View(res$roster$base)            # unweighted results (for fsl/wash: res$base)

an$run_quality_checks()
an$get("..overall_score")

an$run_outputs()
str(an$tables, max.level = 3)            # list of tables (public field)
str(an$visualizations, max.level = 3)    # list of charts (public field)
# e.g. an$visualizations$roster$weighted[[1]]   or   an$tables$deaths$unweighted[[1]]
