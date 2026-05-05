#────────────────────────────────────────────────
# 02 - Merge data + construct variables
# Date: 03.05.2026
#────────────────────────────────────────────────

library(tidyverse)
library(lubridate)
library(gerda)

load("data/clean/01_raw_loaded.RData")

# ── 1. Add 2023/2024 population into tax data ────────────────────────────────

tax_raw <- tax_raw %>%
  left_join(
    pop2324_raw %>%
      mutate(year = as.integer(year)) %>%
      select(ags, year, population_pop = population),
    by = c("ags", "year")
  ) %>%
  mutate(
    population = coalesce(population, population_pop) # use old population only use joined when old is empty (2023/24)
  ) %>%
  select(-population_pop)

table(is.na(tax_raw$population)) 
# Note: after desk research these seem to be no longer existent municipalities they forgot to clean from the 23-24 tax data
tax_raw <- tax_raw %>% filter(!is.na(population))

table(is.na(tax_raw$tax_gewerbe)) 
# Note: this is 2003/2004 Brandenburg that were merged (no automatic weighted tax lever) + Berlin 2023-24 no disaggregated tax available
# Either are filtered out later as there are no mayoral elections in these states


# ── 2. Collapse duplicate tax rows but keep duplicate flag ───────────────────

# Inspect duplicates
inspect <- tax_raw %>% 
  group_by(year, ags) %>%
  summarise(count = n(), .groups = "drop") %>%
  filter(count > 1) %>%
  left_join(tax_raw, by = c("year", "ags")) 
# Note: These mostly true duplicates (42 obs. / 21 distinct) from 2005 Brandenburg, Bad Kreuznach (NRW) 2014 is split (handled below)

# Drop duplicates
tax_raw <- tax_raw %>%
  distinct()

# Adapt tax data to flag duplicates
tax_raw <- tax_raw %>%
  group_by(year, ags) %>%
  summarise(
    municipality_tax = first(municipality),
    population = sum(population, na.rm = TRUE),
    tax_grundA = first(na.omit(tax_grundA)),
    tax_grundB = first(na.omit(tax_grundB)),
    tax_gewerbe = first(na.omit(tax_gewerbe)),
    .groups = "drop"
  )


# ── 3. Prepare mayoral data ──────────────────────────────────────────────────
valid_ags <- tax_raw %>% distinct(ags)

mayor <- mayor_raw %>%
  filter(
    election_type %in% c("Bürgermeisterwahl", "Oberbürgermeisterwahl"), # these still include Kreis-level elections (flag to Hanno Hilbig!)
    election_year %in% c(2003:2022) , # only races in relevant timeframe (less headache identifying missing councils later),
    ags %in% valid_ags$ags, # only races at the right level i.e. for where there is municipal tax data (avoids e.g. Kreis Düren "OB-Wahl" which is actually Landtag)
  ) %>%
  group_by(ags, election_date, election_date_sw, election_type) %>%
  mutate(
    race_id = cur_group_id(), # mayoral race id based on ags, election dates and type (should be unique i.e. not both in same ags)
    candidate_id = row_number()
  ) %>%
  ungroup() %>%
  mutate(
    mayor_date = election_date,
    runoff_date = election_date_sw,
    relevant_mayor_date = coalesce(runoff_date, mayor_date),
    final_voteshare = coalesce(candidate_voteshare_sw, candidate_voteshare_hw),
    final_rank = coalesce(candidate_rank_sw, candidate_rank_hw)
  ) %>%
  select(-candidate_first_name, -candidate_last_name, -candidate_name, -candidate_gender,
                  -candidate_birth_year, -candidate_profession, -office_type, 
                  -candidate_gender_source, -candidate_gender_method, -candidate_gender_prob, 
                  -candidate_name_origin, -candidate_name_origin_conf, -candidate_name_origin_method, 
                  -candidate_migration_bg, -candidate_migration_bg_prob, -candidate_local_surname, 
                  -candidate_surname_county_share, -candidate_surname_n_counties, -candidate_surname_overrep_ratio)

# ── 4. Prepare council data ──────────────────────────────────────────────────

council <- council_raw %>%
  mutate(
    council_date = election_date,
    council_year = election_year
  )


# ── 5. Merge last council election before mayoral election ───────────────────

council_last <- mayor %>%
  distinct(race_id, ags, relevant_mayor_date) %>%
  inner_join(council, by = "ags", relationship = "many-to-many") %>% # m:m join mayoral race - council elections on ags
  filter(council_date <= relevant_mayor_date) %>% # drop all obs. where council is after relevant mayoral race, keeps simultaneous elections (!, endogenity?)
  group_by(race_id) %>%
  slice_max(council_date, n = 1, with_ties = FALSE) %>% # keep only the most closest council date
  ungroup() %>%
  select(
    race_id,
    council_date,
    council_year,
    cdu_csu, spd, fdp, linke_pds, gruene, afd, piraten, die_partei, freie_wahler, bsw, other
  ) %>%
  rename_with(~ paste0("council_", .x), -race_id)

mayor_council <- mayor %>%
  left_join(council_last, by = "race_id")


# ── 6. Merge tax data at t, t+1, t+2 ─────────────────────────────────────────

tax_t <- tax_raw %>%
  rename(election_year = year) %>%
  select(-municipality_tax) %>%
  rename_with(~ paste0(.x, "_t"), -c(ags, election_year))

tax_t1 <- tax_raw %>%
  mutate(election_year = year - 1) %>%
  select(-municipality_tax) %>%
  select(-year) %>%
  rename_with(~ paste0(.x, "_t1"), -c(ags, election_year))

tax_t2 <- tax_raw %>%
  mutate(election_year = year - 2) %>%
  select(-municipality_tax) %>%
  select(-year) %>%
  rename_with(~ paste0(.x, "_t2"), -c(ags, election_year))

analysis_raw <- mayor_council %>%
  left_join(tax_t,  by = c("ags", "election_year")) %>%
  left_join(tax_t1, by = c("ags", "election_year")) %>%
  left_join(tax_t2, by = c("ags", "election_year"))
  

# ── 7. Tax outcome variables ─────────────────────────────────────────────────

analysis_raw <- analysis_raw %>%
  mutate(
    d_tax_gewerbe_t2 = tax_gewerbe_t2 - tax_gewerbe_t, # difference business tax t and t+2
    d_tax_grundA_t2  = tax_grundA_t2 - tax_grundA_t,
    d_tax_grundB_t2  = tax_grundB_t2 - tax_grundB_t,
    
    missing_tax_t1_or_t2 = if_else(
      is.na(tax_gewerbe_t1) | is.na(tax_gewerbe_t2), # dummy indicating tax not available (due to geography change)
      1L, 0L
    )
  )

# Check attrition of municipal tax not available for full time period
table(analysis_raw$missing_tax_t1_or_t2)
## Note: Missing values here are likely driven by municipal reforms / ags changes


# ── 8. Collapse to race-level (winner vs runner-up) ─────────────────────────

analysis_race <- analysis_raw %>%
  filter(final_rank %in% c(1, 2)) %>%
  mutate(
    is_conservative = str_detect(str_to_upper(candidate_party), "CDU|CSU") # "treatment" mayors have to be affiliated to one of them
  ) %>%
  group_by(race_id) %>%
  filter(
    n() == 2,
    sum(is_conservative, na.rm = TRUE) == 1  # no conservative v. conservative races
  ) %>%
  summarise(
    ags = first(ags),
    ags_name = first(ags_name),
    state = first(state),
    election_year = first(election_year),
    relevant_mayor_date = first(relevant_mayor_date),
    relevant_council_data = first(council_council_date),
    population = first(population_t),
    
    tax_gewerbe_t = first(tax_gewerbe_t),
    tax_gewerbe_t2 = first(tax_gewerbe_t2),
    d_tax_gewerbe_t2 = first(d_tax_gewerbe_t2),
    d_tax_grundA_t2  = first(d_tax_grundA_t2),
    d_tax_grundB_t2  = first(d_tax_grundB_t2),
    missing_tax_t1_or_t2 = first(missing_tax_t1_or_t2),
    
    council_cdu_csu = first(council_cdu_csu),
    council_spd = first(council_spd),
    council_fdp = first(council_fdp),
    council_linke_pds = first(council_linke_pds),
    council_gruene = first(council_gruene),
    council_afd = first(council_afd),
    council_freie_wahler = first(council_freie_wahler),
    council_other = first(council_other),
    
    has_stichwahl = first(has_stichwahl),
    conservative_voteshare = final_voteshare[is_conservative][1],
    runnerup_voteshare = final_voteshare[!is_conservative][1],
    
    margin = final_voteshare[is_conservative][1] -
      final_voteshare[!is_conservative][1],
    
    treatment = case_when(
      margin >= 0 ~ 1,
      margin < 0 ~ 0,
      TRUE ~ NA),
    
    conservative_party = candidate_party[is_conservative][1],
    opponent_party = candidate_party[!is_conservative][1],
    winner_party = candidate_party[which.max(final_voteshare)],
    runnerup_party = candidate_party[which.min(final_voteshare)],
    
    .groups = "drop"
  )

# Check for missing margins
sum(is.na(analysis_race$margin))
# Note: The 26 n/a are races where opposing party was n/a (usually opponent was unaffiliated)
analysis_race <- analysis_race %>%
  filter(!is.na(opponent_party))

# Filter to only intepretable opponents (i.e. omit local lists, etc.), use GERDA party names
analysis_race <- analysis_race %>%
  mutate(
    conservative_party_clean = case_when(      
      str_detect(conservative_party, "CDU") ~ "cdu",
      str_detect(conservative_party, "CSU") ~ "csu",
  )) %>%
  mutate(
    opponent_first = str_extract(opponent_party, "^[^/]+") %>%
      str_trim(),
    opponent_party_clean = case_when(
      str_detect(opponent_first, "SPD") ~ "spd",
      str_detect(opponent_first, "GRÜN") ~ "gruene",
      str_detect(opponent_first, "LINKE") ~ "linke_pds",
      str_detect(opponent_first, "FDP") ~ "fdp",
      str_detect(opponent_first, "FREIE W") ~ "freie_wahler", # potentially omit FW due to ideological ambiguity (?)
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(opponent_party_clean))
# Note: The assignment role here is the first party mentioned is the main and thus clean party, could drop combined candidates as robustness!

# ── 9. Council alignment variables ───────────────────────────────────────────

analysis_race <- analysis_race %>%
  mutate(
    across(
      c(council_cdu_csu, council_spd, council_fdp, council_linke_pds,
        council_gruene, council_afd, council_freie_wahler, council_other),
      ~ replace_na(.x, 0) # in GERDA council parties with n/a received no recorded votes
    )
  ) %>%
  mutate(
    council_conservative_largest =
      as.numeric(
        council_cdu_csu == pmax(
          council_cdu_csu, council_spd, council_fdp, 
          council_linke_pds, council_gruene,
          council_afd, council_freie_wahler, 
          council_other, na.rm = TRUE
        )
      )
  )


# ── 10. Ideological distance using ParlGov labels  ───────────────────────────

parties_list <- c("cdu", "csu", "spd", "linke_pds", "fdp", "gruene", "afd", "freie_wahler") 
parties <- c("cdu", "csu", "spd", "linke_pds", "fdp", "gruene", "afd", "freie_wahler") %>% as.tibble()
parties <- parties %>% mutate(left_right = party_crosswalk(parties_list, "left_right"))

analysis_race <- analysis_race %>%
  left_join(
    parties %>%
      rename(opponent_party_clean = value,
             opponent_left_right = left_right),
    by = "opponent_party_clean"
  ) %>%
  mutate(
    cdu_left_right = parties$left_right[parties$value == "cdu"],
    csu_left_right = parties$left_right[parties$value == "csu"],
    ideological_distance = case_when(
      conservative_party_clean == "cdu" ~ abs(cdu_left_right - opponent_left_right),
      conservative_party_clean == "csu" ~ abs(csu_left_right - opponent_left_right)
  )
)

# ── 11. Omit true duplicates, create samples ────────────────────────────────

# Due to a GERDA issue some races with runoffs had the runoff candidates in a second time, 
# so we created race_ids for these race twice (this is 11 / 2769 relevant elections, all NRW 2020 issues)

# drop them (flagged in an email to GERDA maintainers)

analysis_race <- analysis_race %>%
  group_by(ags, relevant_mayor_date) %>%
  filter(n() == 1) %>%
  ungroup()

# full estimation sample (avoids n/a ib d_tax_gewerbe_t2)
analysis_sample <- analysis_race %>%
  filter(
    !is.na(margin),
    !is.na(treatment),
    !is.na(d_tax_gewerbe_t2),
    !is.na(council_conservative_largest),
    !is.na(ideological_distance)
  )

# Manual and width subsamples
analysis_sample_2 <- analysis_sample %>%
  filter(abs(margin) <= 0.02)

analysis_sample_5 <- analysis_sample %>%
  filter(abs(margin) <= 0.05)

# ── 12. Save full and 5%, 2% subsets ─────────────────────────────────────────────────────────────────

save(
  analysis_race, analysis_sample, analysis_sample_2, analysis_sample_5,
  file = "data/clean/02_merged.RData"
)