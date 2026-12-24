# ---- Library ----
library(tidyverse)
library(janitor)
library(openxlsx2)


# ---- 1. FILE PATHS & SETTINGS ----
path_raw           <- "02_raw_data/2025_PIE_TDP_WATERSHEDS_ID_RERUN_RAW.csv"
path_template_file <- "00_templates/00_practice_TDP_template.xlsx"
path_saved_file    <- "04_tidy_data/00_practice_tidy.xlsx"

survey_name <- "2025 PIE WatershedsJuly to Nov ID TDP"      # goes in Data!B2

# goes in Data!B4. NULL = read the name from the raw file (the "Analyst:" line, B7 in the CSV).
# To set it by hand, type the name instead, e.g. analyst <- "Rachel Einecker"
analyst <- NULL


# ---- 2. IMPORT RAW FILE ----
raw_lines  <- read_lines(path_raw)
header_row <- which(str_starts(raw_lines, "RowID,"))[1]   # sample table header line
stopifnot("Could not find the 'RowID,' header line in the raw file" = !is.na(header_row))

get_meta <- function(key) {
  raw_lines |>
    str_subset(paste0("^", key, ":")) |>
    first() |>
    str_remove(paste0("^", key, ":,?")) |>
    str_trim()
}
# handles "12/23/2026 03:27:59 PM" and 24-hour "7/9/2026 13:59"
analysis_date <- as_date(parse_date_time(get_meta("Date/Time"),
                                         orders = c("mdY IMS p", "mdY IM p", "mdY HMS", "mdY HM")))
stopifnot("Could not read the date from the raw file's 'Date/Time:' line" = !is.na(analysis_date))

if (is.null(analyst)) analyst <- get_meta("Analyst")
stopifnot("No analyst found in the raw file: type one in the settings at the top" =
            length(analyst) == 1 && !is.na(analyst) && nzchar(analyst))

rep <- read_csv(
  I(paste(raw_lines[header_row:length(raw_lines)], collapse = "\n")),
  col_types = cols(.default = col_character()),
  na = character()
)


# ---- 3. SEPARATE STANDARDS / CHECKS / SAMPLES BY NAME ----
clean_base <- rep |>
  clean_names() |>
  mutate(
    sample_name = str_trim(sample_name),
    wl885_0     = as.numeric(wl885_0)
  ) |>
  filter(!is.na(wl885_0)) |>
  filter(!str_detect(sample_name, regex("junk", ignore_case = TRUE))) |>   # drop junk wherever it is
  mutate(
    row_idx  = row_number(),                                               # numbered after junk is gone
    is_rinse = str_detect(sample_name, regex("^di( |$)", ignore_case = TRUE)),
    # organic = "ATP" anywhere, or the word "Organic" (\\b keeps "Inorganic" from matching)
    is_atp   = str_detect(sample_name, regex("ATP|\\borganic", ignore_case = TRUE)),
    # labelled calibration rows: "Inorganic 0.25", "Organic 3" (standards), "Check 0.5" (checks)
    is_std_name   = str_detect(sample_name, regex("^(inorganic|organic)\\s*[0-9.]+$", ignore_case = TRUE)),
    is_check_name = str_detect(sample_name, regex("^check", ignore_case = TRUE)),
    is_cal   = str_detect(sample_name, "^[0-9.]+$") | is_atp | is_std_name | is_check_name,
    # first number anywhere in the name: "Inorganic 0.25", "3 ATP", "Check 10", "0.5"
    nominal  = as.numeric(str_extract(sample_name, "[0-9]+\\.?[0-9]*"))
  )

# first real sample = first row that is not a rinse, standard or check
first_sample_idx <- clean_base |>
  filter(!is_rinse, !is_cal) |>
  slice(1) |>
  pull(row_idx)
stopifnot("No sample rows found" = length(first_sample_idx) == 1)

clean_base <- clean_base |>
  mutate(
    group = case_when(
      is_rinse                                     ~ "rinse",
      # labelled rows are sorted by their label wherever they sit in the run
      is_std_name & is_atp                         ~ "organic_std",
      is_std_name                                  ~ "inorganic_std",
      is_check_name                                ~ "check",
      # older runs: unlabelled numbers / ATP rows before the first sample are standards, after it checks
      is_cal & row_idx < first_sample_idx & is_atp ~ "organic_std",
      is_cal & row_idx < first_sample_idx          ~ "inorganic_std",
      is_cal                                       ~ "check",
      TRUE                                         ~ "sample"
    )
  )

count(clean_base, group)   # expect: inorganic_std 16, organic_std 6, rinse 2, plus your checks and samples

# standards keep their run order; the concentration comes from the name and is written to Data column B
inorg_abs_df <- clean_base |> filter(group == "inorganic_std") |> select(Nominal = nominal, Abs = wl885_0)
org_abs_df   <- clean_base |> filter(group == "organic_std")   |> select(Nominal = nominal, Abs = wl885_0)

if (nrow(inorg_abs_df) != 16 || nrow(org_abs_df) != 6) {
  print(count(clean_base, group))
  stop("Expected 16 inorganic / 6 organic standards, got ",
       nrow(inorg_abs_df), " / ", nrow(org_abs_df))
}

checks_clean <- clean_base |>
  filter(group == "check") |>
  # first number anywhere in the name: handles "3 ATP", "3ATP", "ATP 3", "0.5"
  mutate(nominal = as.numeric(str_extract(sample_name, "[0-9]+\\.?[0-9]*"))) |>
  arrange(is_atp, nominal, row_idx)
stopifnot("A check has no numeric nominal in its name" = !anyNA(checks_clean$nominal))

check_df <- checks_clean |> select(Nominal = nominal, Abs = wl885_0)
stopifnot(nrow(check_df) <= 26)

name_pat <- "^(.*?)\\s+([A-Za-z]{3}\\s+\\d{4})$"

samples_clean <- clean_base |>
  filter(group == "sample") |>
  mutate(
    # "Site Mon YYYY" is split into site + date. Any other name (e.g. "7/13/2025") is kept whole
    # as the sample name in the first column, and Site stays blank.
    site      = replace_na(str_match(sample_name, name_pat)[, 2], ""),
    date_part = coalesce(str_match(sample_name, name_pat)[, 3], sample_name),
    key       = paste(site, date_part)
  )

sample_df <- samples_clean |> select(Date = date_part, Site = site, Abs = wl885_0)
stopifnot(nrow(sample_df) <= 100)

# Final Values: one row per sample. A sample named exactly like another plus " rep"
# (e.g. "8/9/2025" and "8/9/2025 rep") is treated as one sample. Its TDP cell gets a visible
# Excel formula that averages the Data-sheet TDP of each run row, e.g. =AVERAGE(Data!D69,Data!D84).
# A sample with no rep just points at its own Data row, e.g. =Data!D70.
rep_pat <- regex("\\s+rep$", ignore_case = TRUE)

final_df <- samples_clean |>
  mutate(
    data_row  = 68 + row_number(),                          # row this sample has on the Data sheet
    base_name = str_remove(sample_name, rep_pat),
    grp       = match(base_name, unique(base_name)),        # keeps run order
    f_site    = replace_na(str_match(base_name, name_pat)[, 2], ""),
    f_date    = coalesce(str_match(base_name, name_pat)[, 3], base_name)
  ) |>
  group_by(grp) |>
  summarise(
    Name    = first(f_date),
    Site    = first(f_site),
    n_rows  = n(),
    Formula = if (n() == 1) paste0("Data!D", data_row) else
                paste0("AVERAGE(", paste0("Data!D", data_row, collapse = ","), ")"),
    .groups = "drop"
  ) |>
  mutate(Comments = if_else(n_rows > 1, "Value averaged from reps", ""))

print(filter(final_df, n_rows > 1))   # which samples were averaged
stopifnot(nrow(final_df) <= 100)

# Data-sheet rows that belong to a sample with a rep (the original and its "rep" row): get highlighted
rep_rows <- samples_clean |>
  mutate(data_row  = 68 + row_number(),
         base_name = str_remove(sample_name, rep_pat)) |>
  group_by(base_name) |>
  filter(n() > 1) |>
  pull(data_row)


# ---- 4. OPEN TEMPLATE & PASTE RAW FILE AS-IS ----
wb <- wb_load(path_template_file)

sheet_raw <- wb_get_sheet_names(wb) |> as.character() |> str_subset("^raw data")
stopifnot("Raw data sheet not found in template" = length(sheet_raw) == 1)

meta_block <- tibble(line = raw_lines[seq_len(header_row - 1)]) |>
  separate_wider_delim(
    line, delim = ",", names = c("V1", "V2"),
    too_many = "merge", too_few = "align_start"
  ) |>
  mutate(across(everything(), ~ na_if(.x, "")))

table_block <- rep |>
  mutate(
    across(where(is.character), ~ na_if(.x, "")),
    RowID           = as.integer(RowID),
    `WL885.0`       = as.numeric(`WL885.0`),
    `Dilution Rate` = as.numeric(`Dilution Rate`)
  )

# stop at the last row that has a Sample Name: everything below it (the empty rows the
# instrument leaves at the bottom of the CSV) is not pasted, so those rows stay empty
last_named_row <- max(which(!is.na(table_block$`Sample Name`)))
table_block    <- table_block |> slice(seq_len(last_named_row))

wb <- wb |>
  wb_add_data(sheet = sheet_raw, x = meta_block,  start_col = 1, start_row = 1,
              col_names = FALSE, na.strings = "") |>
  wb_add_data(sheet = sheet_raw, x = table_block, start_col = 1, start_row = header_row,
              col_names = TRUE,  na.strings = "")


# ---- 5. PLACE DATA (formulas are already in the template) ----
n_inorg <- sum(!checks_clean$is_atp)
n_atp   <- sum(checks_clean$is_atp)

wb <- wb |>
  # header info
  wb_add_data(sheet = "Data", x = survey_name,   start_col = "B", start_row = 2, col_names = FALSE) |>
  wb_add_data(sheet = "Data", x = analysis_date, start_col = "B", start_row = 3, col_names = FALSE) |>
  wb_add_data(sheet = "Data", x = analyst,       start_col = "B", start_row = 4, col_names = FALSE) |>
  # standards: inorganic C6:C21, organic C22:C27
  # (concentration -> B, absorbance -> C: the concentrations come from the sample names)
  wb_add_data(sheet = "Data", x = inorg_abs_df,  start_col = "B", start_row = 6,  col_names = FALSE) |>
  wb_add_data(sheet = "Data", x = org_abs_df,    start_col = "B", start_row = 22, col_names = FALSE) |>
  # checks: nominal -> B, absorbance -> C, from row 38; group labels in A
  wb_add_data(sheet = "Data", x = check_df,      start_col = "B", start_row = 38, col_names = FALSE) |>
  wb_add_data(sheet = "Data", x = "Inorganic",   start_col = "A", start_row = 38, col_names = FALSE)

if (n_atp > 0) {
  wb <- wb_add_data(wb, sheet = "Data", x = "Organic",
                    start_col = "A", start_row = 38 + n_inorg, col_names = FALSE)
}

wb <- wb |>
  # samples: date -> A, site -> B, absorbance -> C, from row 69
  wb_add_data(sheet = "Data", x = sample_df, start_col = "A", start_row = 69, col_names = FALSE) |>
  # Final Values: name + site -> A:B, comments -> D (TDP formulas go in column C just below)
  wb_add_data(sheet = "Final Values", x = select(final_df, Name, Site), start_col = "A", start_row = 6, col_names = FALSE) |>
  wb_add_data(sheet = "Final Values", x = select(final_df, Comments),   start_col = "D", start_row = 6, col_names = FALSE)

# Final Values TDP (column C): one visible formula per sample, pointing at its Data-sheet rows
for (i in seq_len(nrow(final_df))) {
  wb <- wb_add_formula(wb, sheet = "Final Values", x = final_df$Formula[i], dims = paste0("C", 5 + i))
}

# Light green on Data columns A:D for the rows of samples that have a rep
for (r in rep_rows) {
  wb <- wb_add_fill(wb, sheet = "Data", dims = paste0("A", r, ":D", r),
                    color = wb_color(hex = "FFC6EFCE"))
}

# Left-align everything on the two report sheets (also covers cells the script filled in)
wb <- wb |>
  wb_add_cell_style(sheet = "Data",         dims = "A1:L180", horizontal = "left") |>
  wb_add_cell_style(sheet = "Final Values", dims = "A1:D105", horizontal = "left")


# ---- 6. FILE MANAGEMENT & SAVE ----
dir.create(dirname(path_saved_file), showWarnings = FALSE, recursive = TRUE)

if (file.exists(path_saved_file)) {
  file.copy(path_saved_file,
            str_replace(path_saved_file, "\\.xlsx$", "_backup.xlsx"),
            overwrite = TRUE)
}

wb_save(wb, path_saved_file, overwrite = TRUE)