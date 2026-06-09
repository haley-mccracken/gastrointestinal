# Install and load packages ====================================================
packages <- c(
  "RPostgres",
  "DBI",
  "tidyverse",
  "dbplyr",
  "lubridate",
  "DescTools",
  "janitor",
  "ggplot2",
  "plotly",
  "gt",
  "table1",
  "devtools",
  "default",
  "tictoc",
  "rairtable",
  "whereami",
  "openxlsx",
  "huxtable",
  "DT",
  "here",
  "readxl",
  "networkD3",
  "survival",
  "gtsummary",
  "htmltools",
  "htmlwidgets",
  "ggplot2",
  "patchwork"
)

# Install packages not yet installed
installed_packages <- packages %in% rownames(installed.packages())

if (any(installed_packages == FALSE)) {
  renv::install(packages[!installed_packages], type = "binary", prompt = FALSE, verbose = TRUE)
}

# bstfun is a gtsummary helper not on CRAN
if (!"bstfun" %in% rownames(installed.packages())) {
  remotes::install_github("ddsjoberg/bstfun")
}

# Packages loading
invisible(lapply(packages, library, character.only = TRUE))

# Change default args
default::default(arrange) <- list(.by_group = TRUE) # always include group cols

# install.packages("devtools")
devtools::install_git("git@github.com:verantos-dev/verantos.git", force = TRUE)
library(verantos)
readRenviron(here::here(".env"))
# snowflake params =============================================================
#source(here::here("initialize/snowflake.R"))

# definitions ==================================================================
source(here::here("initialize/definitions.R"))

# functions ====================================================================
rndr = function(x, ...){
  y = render.default(x, ...)
  if(is.logical(x)) y[[2]] else y
}

# renders rmd with jobs so you can simultaneously work while running report
render_with_jobs <- function(){

  rstudioapi::verifyAvailable()
  jobs_file <- tempFile(tmpdir = "/tmp", fileext  = ".R")
  rmd_to_render <- rstudioapi::selectFile(caption = "Choose an Rmd file...",
                                          filter  = "Rmd files (*.Rmd)")

  if(is.null(rmd_to_render)){
    stop("You must choose an Rmd file to proceed!")
  }
  cat(paste0('rmarkdown::render("',rmd_to_render,'")'), file = jobs_file)
  rstudioapi::jobRunScript(path = jobs_file,
                           name = basename(rmd_to_render),
                           workingDir = getwd())

  Sys.sleep(5)
  file.remove(jobs_file)
}

writeDataFrameToDB <-
  function(data_frame,
           connection = con,
           target_schema = schema_name,
           target_table = deparse(substitute(data_frame))) {
    dbWriteTable(
      conn = connection,
      name = Id(schema = target_schema, table = target_table),
      value = data_frame,
      copy = TRUE,
      row.names = FALSE,
      overwrite = TRUE,
    )
  }

# For OCS maintenance and all control defined severe asthma meds,
# This function finds the window start date such that no two meds dates
# are within 7 days of each other, but intervening dates do not cause
# "reanchoring". Rather, the 7-day window restarts on the 8th day and
# a new window start date can be chosen.
# This function does not filter so that max days_supply can be gathered
# for each 7-day window per person.
find_window_start <- function(df, datecol) {
  datecol <- enquo(datecol)
  result_dates <- as.Date(character(0))  # Initialize an empty date vector
  exclusion_date <- df %>% pluck(rlang::as_name(datecol)) %>% first()

  for (i in 1:nrow(df)) {
    current_date <- pluck(df, rlang::as_name(datecol))[i]
    if (current_date >= exclusion_date) {
      result_dates <- c(result_dates, current_date)
      exclusion_date <- current_date + 7
    }
  }

  df %>%
    mutate(window_start = if_else(!!datecol %in% result_dates, !!datecol, NA)) %>%
    group_by(person_id) %>%
    fill(window_start, .direction = c("down"))
}

get_patient_years <-
  function(schema_name = "trust_dataset_a6",
           table = c(
             "observation",
             "condition_occurrence",
             "device_exposure",
             "drug_exposure",
             "measurement",
             "observation",
             "procedure_occurrence"
           ),
           start_date_column = "observation_date",
           end_date_column = as.character(NA),
           vocabulary_id_column = "observation_vocabulary_id",
           snowflake,
           testing = FALSE) {
    table <- match.arg(table)

    tictoc::tic(glue::glue(schema_name, ": ", table))

    start_date_column <- sym(start_date_column)
    vocabulary_id_column <- sym(vocabulary_id_column)

    if (is.na(end_date_column)) {
      output <- tbl(con, in_schema(schema_name, if_else(snowflake, toupper(table), table))) %>%
        filter(!is.na(!!start_date_column)) %>%
        {
          `if` (testing,
                head(., n = 100),
                .)
        } %>%
        mutate(
          data_element = case_when
          (
            grepl("CLAIM", dataset_id) &
              (is.na(visit_occurrence_id)) &
              !!vocabulary_id_column == "NDC" ~ "Pharmacy Claim",
            grepl("CLAIM", dataset_id) ~ "Medical Claim",
            grepl("STRUCTURED", dataset_id) ~ "EHR Structured",
            grepl("CURATED", dataset_id) ~ "EHR Unstructured",
            TRUE ~ as.character(NA)
          )
        ) %>%
        distinct(person_id, !!start_date_column,
                 data_element) %>%
        collect() %>%
        mutate(year = as.integer(str_sub(!!start_date_column, 1, 4))) %>%
        filter(!is.na(year)) %>%
        distinct(person_id, year, data_element)


    } else {

      end_date_column <- sym(end_date_column)

      output <- rbind(
        tbl(con, in_schema(schema_name, if_else(snowflake, toupper(table), table))) %>%
          filter(!is.na(!!start_date_column)) %>%
          {
            `if` (testing,
                  head(., n = 100),
                  .)
          } %>%
          mutate(
            data_element = case_when
            (
              grepl("CLAIM", dataset_id) &
                (is.na(visit_occurrence_id)) &
                !!vocabulary_id_column == "NDC" ~ "Pharmacy Claim",
              grepl("CLAIM", dataset_id) ~ "Medical Claim",
              grepl("STRUCTURED", dataset_id) ~ "EHR Structured",
              grepl("CURATED", dataset_id) ~ "EHR Unstructured",
              TRUE ~ as.character(NA)
            )
          ) %>%
          distinct(person_id, !!start_date_column, data_element) %>%
          collect() %>%
          mutate(year = as.integer(str_sub(!!start_date_column, 1, 4
          ))) %>%
          filter(!is.na(year)) %>%
          distinct(person_id, year, data_element),
        tbl(con, in_schema(schema_name, if_else(snowflake, toupper(table), table))) %>%
          filter(!is.na(!!end_date_column)) %>%
          {
            `if` (testing,
                  head(., n = 100),
                  .)
          } %>%
          mutate(
            data_element = case_when
            (
              grepl("CLAIM", dataset_id) &
                (is.na(visit_occurrence_id)) &
                !!vocabulary_id_column == "NDC" ~ "Pharmacy Claim",
              grepl("CLAIM", dataset_id) ~ "Medical Claim",
              grepl("STRUCTURED", dataset_id) ~ "EHR Structured",
              grepl("CURATED", dataset_id) ~ "EHR Unstructured",
              TRUE ~ as.character(NA)
            )
          ) %>%
          distinct(person_id, !!end_date_column,
                   data_element) %>%
          collect() %>%
          mutate(year = as.integer(str_sub(
            !!end_date_column, 1, 4
          ))) %>%
          filter(!is.na(year)) %>%
          distinct(person_id, year, data_element)
      )

    }

    tictoc::toc()
    return(output)

  }

tic_wrapper <- function(text = "outpatient", run, date_col = "exacerbation_date"){
  tictoc::tic(text)

  output <- run

  tictoc::toc()

  # check for any output
  if(output %>% head(1) %>% collect() %>% nrow() > 0){
    expect_date_within_period(output, date_col)
  }
  return(output)

}


expect_date_within_period <- function(df, date_col, period = c(ascertainment_start_date, ascertainment_end_date)) {
  testthat::test_that(
    "test that the dates do not exceed the study period",
    {
      testthat::expect_gte(
        df %>%
          ungroup %>%
          summarize(min = min(!!rlang::sym(date_col), na.rm = T)) %>% pull(),
        period[[1]]
      )

      if(!is.na(period[[2]])){
        testthat::expect_lte(
          df %>%
            ungroup %>%
            summarize(max = max(!!rlang::sym(date_col), na.rm = T)) %>% pull(),
          period[[2]]
        )
      }

    })
}

# using for the 14-day rule application on exacerbation events
process_patient_events <- function(patient_data, gap = 14) {
  # Sort data by event_date
  patient_data <- patient_data %>% arrange(exacerbation_date)

  # Initialize an empty result set
  result <- data.frame()

  # Initialize remaining data
  remaining_data <- patient_data

  while (nrow(remaining_data) > 0) {
    # Get the first event in the remaining data
    anchor_event <- remaining_data[1, ]

    # Define the static 14-day window starting from the current anchor event
    window_end <- anchor_event$exacerbation_date + (gap - 1)

    # Filter events within the current 14-day window
    events_in_window <- remaining_data %>%
      filter(exacerbation_date >= anchor_event$exacerbation_date & exacerbation_date <= window_end)

    events_in_window

    # Select the event with the highest factor in this window
    top_event <- events_in_window %>%
      slice_min(order_by = tibble(exacerbation_type, exacerbation_date), with_ties = FALSE)

    top_event
    # Add the top event to the result set
    result <- bind_rows(result, top_event)

    # Remove events already processed (within the current 14-day window)
    remaining_data <- remaining_data %>%
      filter(exacerbation_date > window_end)
  }

  return(result)
}


# Function to display a specific page of plots
show_page <- function(page, plot_set, cohort = "cohort1") {
  plots_per_page <- 8
  total_pages <- ceiling(length(plot_set) / plots_per_page)
  cli::cli_text("pages created for {.val {cohort}}: {.emph {total_pages}}")

  start <- (page - 1) * plots_per_page + 1
  end <- min(page * plots_per_page, length(plot_set))
  selected_plots <- plot_set[start:end]

  if (length(selected_plots) > 1) {
    subplot(selected_plots, nrows = 2, shareX = FALSE, shareY = FALSE, margin = 0.05)
  } else {
    selected_plots[[1]]
  }
}

get_contiguous_enrollment <- function(schema_name, allowable_gap = 45, ascertainment_period_only = TRUE){

  tbl(con, in_schema(
    schema_name,
    "PAYER_PLAN_PERIOD"
  )) %>%
    rename_with(tolower) %>%
    distinct(
      person_id,
      plan_concept_name,
      payer_plan_period_start_date,
      payer_plan_period_end_date,
      dataset_id
    ) %>%
    mutate(
      payer_plan_period_start_date = coalesce(payer_plan_period_start_date, payer_plan_period_end_date),
      payer_plan_period_end_date = coalesce(payer_plan_period_end_date, payer_plan_period_start_date)
    ) %>%
    collect() %>%
    distinct(person_id,
             payer_plan_period_start_date,
             payer_plan_period_end_date) %>%
    group_by(person_id) %>%
    arrange(payer_plan_period_start_date,
            payer_plan_period_end_date,
            .by_group = TRUE) %>%
    mutate(
      cum_end_date = as.Date(cummax(as.numeric(
        lag(
          payer_plan_period_end_date,
          default = first(payer_plan_period_end_date)
        )
      )), origin = "1970-01-01"),
      plan_index = cumsum(payer_plan_period_start_date > cum_end_date + allowable_gap)
    ) %>%
    group_by(person_id, plan_index) %>%
    mutate(
      payer_plan_period_start_date = min(payer_plan_period_start_date, na.rm = TRUE),
      payer_plan_period_end_date = max(payer_plan_period_end_date, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    distinct(person_id,
             payer_plan_period_start_date,
             payer_plan_period_end_date) %>%
    rename(min_coverage_month = payer_plan_period_start_date,
           max_coverage_month = payer_plan_period_end_date) %>%
    {
      # study period only
      `if` (ascertainment_period_only,
            filter(.,
                   min_coverage_month <= ascertainment_end_date,
                   max_coverage_month >= ascertainment_start_date) %>%
              mutate(min_coverage_month_censored = case_when
                     (
                       min_coverage_month <= ascertainment_start_date & max_coverage_month >= ascertainment_start_date ~ ascertainment_start_date,
                       TRUE ~ min_coverage_month

                     ),
                     max_coverage_month_censored = case_when
                     (
                       max_coverage_month >= ascertainment_end_date & min_coverage_month <= ascertainment_end_date ~ ascertainment_end_date,
                       TRUE ~ max_coverage_month

                     ),
                     coverage_days = as.integer(difftime(max_coverage_month_censored, min_coverage_month_censored, unit = "days")),
                     coverage_months = round(coverage_days / 30.5, 2)) %>%
              group_by(person_id) %>%
              arrange(.by_group = TRUE) %>%
              mutate(total_coverage_months = sum(coverage_months)) %>%
              ungroup, .)
    }

}


is_json <- function(x) {
  "json" %in% class(x)
}

as.json <- function(x) {class(x) <- "json"; x}

write_to_snowflake_in_batches <- function(conn, table_name, df, batch_size = 1000, append = TRUE) {
  # Get total number of rows
  total_rows <- nrow(df)

  # Determine the number of batches
  num_batches <- ceiling(total_rows / batch_size)

  message("Starting batch write to Snowflake...")

  for (i in seq_len(num_batches)) {
    # Define row indices for the current batch
    start_idx <- ((i - 1) * batch_size) + 1
    end_idx <- min(i * batch_size, total_rows)

    # Subset the dataframe for this batch
    df_batch <- df[start_idx:end_idx, , drop = FALSE]

    # Write batch to Snowflake
    dbWriteTable(
      conn = conn,
      name = table_name,
      value = df_batch,
      append = append,
      overwrite = !append & (i == 1)  # Overwrite only for the first batch if append = FALSE
    )

    message(sprintf("Batch %d of %d written (%d rows)", i, num_batches, nrow(df_batch)))
  }

  message("Finished writing all batches to Snowflake!")
}

# Prep to write ================================================================
cohort_flags <- tibble::tribble(
  ~cohort,~flags,
  "COHORT1A","insights3_cohort1a_flag_cohort1",
  "COHORT1B","insights3_cohort1b_flag_cohort1",
  "COHORT2A","insights3_cohort2a_flag_cohort2",
  "COHORT2B","insights3_cohort2b_flag_cohort2",
  "COHORT3","insights3_cohort3_flag_cohort3",
  "COHORT4","insights3_cohort4_flag_cohort4"
)

# ADS generation functions =====================================================
get_column_type <- function(column = df[[colname]]) {
  # column <- df[[colname]]  # Dynamically access the column

  if (inherits(column, "Date")) {
    return("Date")
  } else if (inherits(column, "POSIXt")) {  # Handles datetime formats
    return("Datetime")
  } else if (is.character(column) && all(sapply(column, jsonlite::validate, USE.NAMES = FALSE), na.rm = TRUE)) {
    return("JSON")
  } else {
    return(typeof(column))  # Fallback to typeof()
  }
}

get_results <- function(df, name = "cohort1", verbose = TRUE) {

  results <- tibble::tribble(
    ~cohort,~colname,~data_type,~data_category,~mean,~sd,~median,~min,~max,~Q25,~Q75,~pct_na,~variables,~frequency,~vector_value
  )

  for (i in seq_along(colnames(df))) {
    df <- df %>% mutate(across(where(is.factor), as.character))

    row_count <- df %>% nrow()
    colname <- colnames(df)[i]
    column_data <- df[[colname]]
    column_data_filtered <- df[[colname]][!is.na(df[[colname]])]
    # JSON fields aren't recognized unless filtered data is put into the function
    # as the get_column_type function recognizes NA values as character
    data_type <- get_column_type(column_data_filtered)

    if(verbose) {cli::cli_text("{.val {colname}}: {.val {data_type}}")}

    if (data_type == "Date") {
      results <- results %>%
        add_row(
          cohort = name,
          colname = colname,
          data_type = data_type,
          data_category = "Date",
          median = as.character(median(column_data, na.rm = TRUE)),
          min = as.character(min(column_data, na.rm = TRUE)),
          max = as.character(max(column_data, na.rm = TRUE)),
          pct_na = round((sum(
            is.na(column_data)
          ) / row_count) * 100, 2),
        )
    }
    if (data_type %in% c("double", "integer")) {
      results <- results %>%
        add_row(
          cohort = name,
          colname = colname,
          data_type = data_type,
          data_category = "continuous",
          mean = as.character(round(mean(
            column_data, na.rm = TRUE
          ), 2)),
          sd = as.character(round(sd(column_data, na.rm = TRUE), 2)),
          median = as.character(round(median(
            column_data, na.rm = TRUE
          ), 2)),
          min = as.character(min(column_data, na.rm = TRUE)),
          max = as.character(max(column_data, na.rm = TRUE)),
          Q25 = as.character(round(
            quantile(column_data, probs = 0.25, na.rm = TRUE), 2
          )),
          Q75 = as.character(round(
            quantile(column_data, probs = 0.75, na.rm = TRUE), 2
          )),
          pct_na = round((sum(
            is.na(column_data)
          ) / row_count) * 100, 2),
        )
    }
    if (data_type %in% c("logical", "character")) {
      df_pre <- df %>%
        select(colname) %>%
        group_by(!!sym(colname)) %>%
        count()

      variables = df_pre %>%
        pull(!!sym(colname))

      frequency <- df_pre %>%
        pull(n)

      results <- results %>%
        add_row(
          cohort = name,
          colname = colname,
          data_type = data_type,
          data_category = "categorical",
          pct_na = round((sum(
            is.na(column_data)
          ) / row_count) * 100, 2),
          variables = sapply(list(variables), jsonlite::toJSON),
          frequency = sapply(list(frequency), jsonlite::toJSON)
        )
    }
    if (data_type == "JSON") {

      results <- results %>%
        add_row(
          cohort = name,
          colname = colname,
          data_type = data_type,
          data_category = "vector",
          pct_na = round((sum(
            is.na(column_data)
          ) / row_count) * 100, 2),
          vector_value = if_else(!is.na(df[[colname]][!is.na(df[[colname]])][[1]]), df[[colname]][!is.na(df[[colname]])][[1]], NA_character_)
        )
    }
  }
  return(results)
}

get_ads_field <- function(){
  read_csv("references/INSIGHTS3 data type dictionary.csv",show_col_types = FALSE) %>%
    mutate(field_name = `field name`,
           cohort = toupper(cohort)) %>%
    select(-`field name`, -json)
}

process_ads <- function(write_snowflake = FALSE, generate_ads_report = TRUE, cohort_process = "COHORT1A", verbose = TRUE){

  cli::cli_text("processing {.val {cohort_process}}")

  truncated_cohort = str_extract(cohort_process,"COHORT[1-9]")

  ads_report_name = paste0(schema_name,"_",cohort_process)

  dfName = paste0(schema_name,"_",truncated_cohort)
  # data dictionary check for engineering
  dfName_dd = paste0(schema_name,"_",truncated_cohort,"_DD")

  flag = cohort_flags %>%
    filter(cohort == cohort_process) %>%
    pull(flags)

  common_fields_pre <- get_ads_field() %>%
    arrange(cohort) %>%
    filter(cohort == truncated_cohort)

  common_fields_list <- common_fields_pre %>%
    pull(field_name)

  data_dictionary <- common_fields_pre %>%
    mutate(field_name = toupper(field_name)) %>%
    select(field_name, type) %>%
    rename_with(toupper) %>%
    mutate(FIELD_NAME = if_else(FIELD_NAME == "PERSON_ID_EXPORT", "PERSON_ID", FIELD_NAME),
           ORDINAL = row_number())

  # write up person id [export] as character then cast with dbGetQuery to set as FLOAT
  # after in SQL so R rounding doesn't affect anything
  df <- cohort_final %>%
    filter(!!sym(flag)) %>%
    select(all_of(common_fields_list)) %>%
    rename_with(toupper) %>%
    rename(PERSON_ID = "PERSON_ID_EXPORT")

  # drop tables if they already exist; otherwise this just keeps appending
  drop_sql <- paste0("DROP TABLE IF EXISTS ",dfName)
  drop_sql_dd <- paste0("DROP TABLE IF EXISTS ",dfName_dd)

  # create table ids to write up to
  table_id <- DBI::Id(database="ANALYSIS", schema="INSIGHTS_3_ADS", table=dfName)
  table_id_dd <- DBI::Id(database="ANALYSIS", schema="INSIGHTS_3_ADS", table=dfName_dd)

  fun <- function(){
    cli::cli_ol()

    if(write_snowflake){
      cli::cli_li("dropping table from snowflake, if exists: ANALYSIS.INSIGHTS_3_ADS.{.emph {dfName}}")
      dbGetQuery(ads, drop_sql)
      cli::cli_li("dropping table from snowflake, if exists: ANALYSIS.INSIGHTS_3_ADS.{.emph {dfName_dd}}")
      dbGetQuery(ads, drop_sql_dd)
      cli::cli_li("writing up to snowflake: ANALYSIS.INSIGHTS_3_ADS.{.emph {dfName}}")
      write_to_snowflake_in_batches(ads, table_name = table_id, df)
      cli::cli_li("recasting: ANALYSIS.INSIGHTS_3_ADS.{.val {dfName}}.PERSON_ID as FLOAT")
      # capture columns with respective order we want, collapse into SQL statements
      query_columns <- paste0("SELECT COLUMN_NAME FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_NAME = '", dfName, "' ORDER BY ORDINAL_POSITION;")
      columns_df <- dbGetQuery(ads, query_columns)
      columns <- setdiff(columns_df$COLUMN_NAME,c("IDN", "PERSON_ID"))
      columns_sql <- paste0(columns, collapse = ", ")

      # create temp table with same column order and person_id cast as a FLOAT value to
      # coincide with expectations / EXPORT
      dbGetQuery(ads, paste0("
    CREATE OR REPLACE TABLE ", paste0(dfName,"_TEMP")," AS
    SELECT
        IDN,  -- Keep other columns as they are
        TRY_CAST(PERSON_ID AS FLOAT) AS PERSON_ID,  ",
                             columns_sql,"
    FROM ",dfName,";"))

      # Swap the new table in place of the original
      dbGetQuery(ads, paste0("DROP TABLE IF EXISTS ",dfName,";"))
      dbGetQuery(ads, paste0("ALTER TABLE ",paste0(dfName,"_TEMP")," RENAME TO ",dfName,";"))
      dbGetQuery(ads, paste0("DROP TABLE IF EXISTS ",paste0(dfName,"_TEMP"),";"))

      cli::cli_li("writing up to snowflake: ANALYSIS.INSIGHTS_3_ADS.{.emph {dfName_dd}}")
      write_to_snowflake_in_batches(ads, table_name = table_id_dd,  data_dictionary)
    }

    cli::cli_li("assigning to global environment: {.var {ads_report_name}}")
    assign(x = ads_report_name, value = df)

    if(generate_ads_report){
      cli::cli_li("running results table for: {.var {ads_report_name}}")
      write_rds(get_results(df, name = ads_report_name, verbose = verbose),paste0("data/",ads_report_name,"_ads_report.rds"))
    }

    cli::cli_end()
  }

  fun()
}

