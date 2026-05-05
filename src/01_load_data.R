#────────────────────────────────────────────────
# 01 - Loading data + first cleaning
# Date: 02.05.2026
#────────────────────────────────────────────────

#────────────────────────────────────────────────
# Prerequisites
#────────────────────────────────────────────────
library(tidyverse)
library(readr)
library(fs)
library(gerda)
library(readxl)

tax_vars <- c(
  "year", "state", "ags", "municipality", "population",
  "tax_grundA", "tax_grundB", "tax_gewerbe"
)

# ── GERDA data (.RDS files) ───────────────────────────────────────────────────
mayor_raw   <- readRDS("data/raw/gerda/mayoral_candidates.rds")
council_raw <- readRDS("data/raw/gerda/municipal_unharm.rds")


# ── Tax data 2003-2004 (.txt files) ───────────────────────────────────────────
tax_cols_2003 <- c("year", "state", "ags", "municipality", "population",
                   "tax_grundA", "tax_grundB", "tax_gewerbe", "note")

tax_cols_2004 <- c("year", "state", "REG_12", "ags", "municipality", "population",
                   "tax_grundA", "tax_grundB", "tax_gewerbe", "note")

tax_files <- list.files(
  "data/raw/tax",
  pattern = "\\.TXT$",
  full.names = TRUE
)

# Import
tax_2003_2004 <- tax_files %>%
  map(function(f) {
    is_2004 <- grepl("2004", basename(f))
    
    df <- read_delim(
      f,
      delim = ";",
      col_names = if (is_2004) tax_cols_2004 else tax_cols_2003,
      skip = 2,
      locale = locale(
        encoding = "latin1",
        decimal_mark = ",",
        grouping_mark = "."
      ),
      col_types = cols(.default = "c")
    )
    
    # Add missing column for 2003
    if (!is_2004) {
      df$REG_12 <- NA_character_
      # place it in the correct position (3rd column)
      df <- df %>%
        dplyr::relocate(REG_12, .after = state)
    }
    df
  }) %>%
  list_rbind()

# Quick clean of wrongly imported rows + note variable
tax_2003_2004 <- tax_2003_2004 %>% 
  filter(year %in% c(2003, 2004)) %>%
  select(-note) %>%
  mutate(
    year = as.integer(year),
    ags = str_replace_all(ags, "\\s+", ""),
    ags = str_pad(ags, width = 8, side = "right", pad = "0"),
    state = str_sub(ags, 1, 2),
    population = parse_number(
      population,
      locale = locale(decimal_mark = ",", grouping_mark = ".")
      ),
    tax_grundA = parse_number(tax_grundA),
    tax_grundB = parse_number(tax_grundB),
    tax_gewerbe = parse_number(tax_gewerbe)
  ) %>%
  select(all_of(tax_vars))

sum(is.na(tax_2003_2004$ags))
table(nchar(tax_2003_2004$ags))


# ── Tax data 2023-2024 (.xls and .xlsx from Destatis) ─────────────────────────

# Function to merge state and ags cells for 8-char ags
make_ags8 <- function(state, ags_raw, regional_key = NA_character_) {
  state <- str_pad(str_remove_all(as.character(state), "\\D"), 2, "left", "0")
  ags_raw <- str_remove_all(as.character(ags_raw), "\\D")
  regional_key <- str_remove_all(as.character(regional_key), "\\D")
  
  case_when(
    # Correct construction from 12-digit regional key / GV-ISys:
    # Bundesland + Kreis = digits 1–5, municipality = digits 10–12
    nchar(regional_key) == 12 ~ paste0(str_sub(regional_key, 1, 5),
                                       str_sub(regional_key, 10, 12)),
    
    # Standard: 6-digit AGS without state prefix
    nchar(ags_raw) == 6 ~ paste0(state, ags_raw),
    
    # Already valid 8-digit AGS
    nchar(ags_raw) == 8 & str_sub(ags_raw, 1, 2) == state ~ ags_raw,
    
    # Weird 8-digit raw code without state prefix
    nchar(ags_raw) == 8 ~ paste0(state, str_sub(ags_raw, 1, 3), str_sub(ags_raw, 6, 8)),
    
    # Fallback
    nchar(ags_raw) < 6 ~ paste0(state, str_pad(ags_raw, 6, "left", "0")),
    
    TRUE ~ ags_raw
  )
}

# Function to read in the excel files
read_tax_file <- function(path) {
  
  year <- str_extract(basename(path), "\\d{4}") %>% as.integer()
  
  sheets <- excel_sheets(path) %>%
    str_subset("^Land \\d{2} .+")
  
  message("Year: ", year, " | Sheets read: ", length(sheets))
  
  map_dfr(sheets, function(sheet) {
    
    raw <- read_excel(
      path,
      sheet = sheet,
      col_names = FALSE,
      col_types = "text"
    )
    
    if (year %in% c(2006, 2007)) {
      
      # 2006/2007 order: Jahr | Reg_12 | Land | AGS | Gemeinde | ...
      raw <- raw %>%
        select(
          year_raw = 1,
          regional_key = 2,
          state = 3,
          ags_raw = 4,
          municipality = 5,
          population = 6,
          tax_property_a = 7,
          tax_property_b = 8,
          tax_gewerbe = 9
        )
      
    } else if (year == 2009) {
      
      # 2009 has extra GV-ISys column
      raw <- raw %>%
        select(
          year_raw = 1,
          state = 2,
          regional_key = 3,
          ags_raw = 4,
          gv_isys = 5,
          municipality = 6,
          population = 7,
          tax_property_a = 8,
          tax_property_b = 9,
          tax_gewerbe = 10
        )
      
    } else {
      
      # Standard order
      raw <- raw %>%
        select(
          year_raw = 1,
          state = 2,
          regional_key = 3,
          ags_raw = 4,
          municipality = 5,
          population = 6,
          tax_property_a = 7,
          tax_property_b = 8,
          tax_gewerbe = 9
        )
    }
    
    raw %>%
      mutate(
        year_raw = parse_integer(year_raw),
        state = str_trim(state),
        regional_key = str_trim(regional_key),
        ags_raw = str_trim(ags_raw),
        municipality = str_squish(municipality),
        
        ags = make_ags8(state, ags_raw, regional_key),
        
        population = parse_number(population),
        tax_property_a = parse_number(tax_property_a),
        tax_property_b = parse_number(tax_property_b),
        tax_gewerbe = parse_number(tax_gewerbe),
        
        year = year,
        sheet = sheet
      ) %>%
      filter(
        year_raw == year,
        !is.na(ags),
        nchar(ags) == 8,
        !is.na(tax_gewerbe)
      ) %>%
      transmute(
        year = as.integer(year),
        state = str_sub(ags, 1, 2),
        ags,
        municipality,
        population,
        tax_grundA = tax_property_a,
        tax_grundB = tax_property_b,
        tax_gewerbe
      )
  })
}

# Load files
tax_files <- list.files(
  "data/raw/tax",
  pattern = "\\.xls[x]?$",
  full.names = TRUE
)

tax_2005_2022 <- map_dfr(tax_files, read_tax_file)
  

tax_2005_2022 %>%
  count(year) %>%
  print(n = Inf)

sum(is.na(tax_2005_2022$ags))
table(nchar(tax_2005_2022$ags))

# ── Tax data 2023-2024 (.csv from regionalstatistik) ─────────────────────────
# Count total lines to calculate how many to read
# n_max = last data row - skip rows = 27141 - 7 = 27134

tax_2023_2024 <- read_delim(
  "data/raw/tax/realsteuer_2023_2024.csv",
  delim = ";",
  col_names = c("date", "ags", "municipality", "tax_gewerbe"),
  skip = 7,
  n_max = 27134,
  locale = locale(
    encoding = "latin1",
    decimal_mark = ".",
    grouping_mark = ","
  ),
  col_types = cols(.default = "c")
) %>%
  mutate(
    year = as.integer(str_extract(date, "\\d{4}")),
    ags = str_replace_all(ags, "\\s+", ""),
    ags = str_pad(ags, width = 8, side = "right", pad = "0"),
    state = str_sub(ags, 1, 2),
    population = NA_real_,
    tax_grundA = NA_real_,
    tax_grundB = NA_real_,
    tax_gewerbe = parse_number(tax_gewerbe)
  ) %>%
  select(all_of(tax_vars))

sum(is.na(tax_2023_2024$ags))
table(nchar(tax_2023_2024$ags))


# ── Population 2023-2024 (.csv from regionalstatistik) ────────────────────────────────
# Count total lines to calculate how many to read
# n_max = last data row - skip rows = 13932 - 7 = 13925

pop2324_raw <- read_delim(
  "data/raw/bevoelkerung_23_24.csv",
  delim = ";",
  skip = 9, 
  n_max = 13925,
  col_names = c(
    "ags", "municipality",
    "pop_2024_total", "pop_2024_male", "pop_2024_female",
    "pop_2023_total", "pop_2023_male", "pop_2023_female"
  ),
  locale = locale(
    encoding = "latin1",
    decimal_mark = ".",
    grouping_mark = ","
  ),
  col_types = cols(.default = "c")
)

# keep only relevant columns and pivot long
pop2324_raw <- pop2324_raw %>%
  mutate(
    population_2024 = as.numeric(pop_2024_total),
    population_2023 = as.numeric(pop_2023_total)
  ) %>%
  select(ags, municipality, population_2024, population_2023) %>%
  pivot_longer(
    cols = starts_with("population_"),
    names_to = "year",
    names_prefix = "population_",
    values_to = "population"
  ) %>%
  filter(!is.na(municipality)) %>% # filters out info lines
  mutate(ags = str_pad(ags, width = 8, side = "right", pad = "0")) # add trailing 0s for city ags
  
sum(is.na(pop2324_raw$ags))
table(nchar(pop2324_raw$ags))


# ── Combine Tax data ─────────────────────────
tax_raw <- bind_rows(
  tax_2003_2004, 
  tax_2005_2022, 
  tax_2023_2024
)

tax_raw %>%
  count(year) %>%
  print(n = Inf)

tax_raw %>%
  count(year, ags) %>%
  filter(n > 1) %>%
  count(year)
# Note: These are most likely municipal mergers with distinct tax rates, but if they are not 
# part of the close elections, I won't bother with them here

table(nchar(tax_raw$ags))
sum(is.na(tax_raw$ags))


# ── Save ──────────────────────────────────────────────────────────────────────
save(mayor_raw, council_raw, tax_raw, pop2324_raw,
     file = "data/clean/01_raw_loaded.RData")
