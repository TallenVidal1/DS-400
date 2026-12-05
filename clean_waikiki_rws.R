# Clean waikiki_rws_results_combined.csv for modeling.
#
# Rules:
#   * Every original column is kept exactly as is. No rows are dropped.
#   * New columns are parsed from the original text. Where the source does not
#     say (e.g. age "?"), the new column is NA. Nothing is filled in or estimated.
#   * `model_ready` = parsed time + known sex + some age info + not a duplicate
#     listing. Filter on it (or not) in your own analysis.
#
# New columns (placed first):
#   time_sec, time_flag          time in seconds; flag = ok / missing / unparsed / out_of_range
#   age_num                      exact age, only where the page gave a plain number
#   age_lo, age_hi, age_source   age-group bounds parsed from the division (or section) label
#   sex_clean, sex_source        M / F from the sex column, else division label, else section label
#   dup_in_year                  TRUE for repeat listings of the same swimmer (same year, name, time, age)
#   model_ready

library(dplyr)
library(readr)
library(stringr)
library(tibble)

d <- read_csv("waikiki_rws_results_combined.csv",
              col_types = cols(.default = col_character()), na = "NA")

for (col in c("time", "age", "sex", "division", "section",
              "name", "first_name", "last_name")) {
  if (!col %in% names(d)) d[[col]] <- NA_character_
}

# ---- Time -> seconds ---------------------------------------------------------
# Under an hour the pages write mm:ss:00 (e.g. 43:49:00 = 43 min 49 s);
# an hour or more is h:mm:ss (e.g. 1:00:04). Rules:
#   3 parts, first <= 5            -> h:mm:ss
#   3 parts, first >= 30, last 00  -> mm:ss:00
#   2 parts, first >= 30           -> mm:ss
# Anything else is left NA and flagged "unparsed" rather than guessed.
t_chr <- str_squish(d$time)
m  <- str_match(t_chr, "^(\\d{1,2}):(\\d{2}(?:\\.\\d+)?)(?::(\\d{2}(?:\\.\\d+)?))?$")
a  <- as.numeric(m[, 2]); b <- as.numeric(m[, 3]); c3 <- as.numeric(m[, 4])

time_sec <- case_when(
  is.na(a) | b >= 60                          ~ NA_real_,
  !is.na(c3) & a <= 5 & c3 < 60               ~ a * 3600 + b * 60 + c3,
  !is.na(c3) & a >= 30 & c3 == 0              ~ a * 60 + b,
  is.na(c3) & a >= 30                         ~ a * 60 + b,
  TRUE                                        ~ NA_real_
)
time_flag <- case_when(
  is.na(t_chr) | t_chr == ""                  ~ "missing",
  is.na(time_sec)                             ~ "unparsed",
  time_sec < 1800 | time_sec > 14400          ~ "out_of_range",   # under 30 min or over 4 h
  TRUE                                        ~ "ok"
)

# ---- Age ---------------------------------------------------------------------
a_chr   <- str_squish(d$age)
age_num <- suppressWarnings(as.integer(
  if_else(str_detect(a_chr, "^\\d{1,2}$"), a_chr, NA_character_)))
age_num <- if_else(age_num >= 1L & age_num <= 99L, age_num, NA_integer_)

age_range <- function(x) {
  mm <- str_match(str_squish(coalesce(x, "")), "(\\d{1,2})\\s*[-\u2013]\\s*(\\d{1,2})")
  list(lo = as.integer(mm[, 2]), hi = as.integer(mm[, 3]))
}
r_div <- age_range(d$division)
r_sec <- age_range(d$section)
age_lo     <- coalesce(r_div$lo, r_sec$lo)
age_hi     <- coalesce(r_div$hi, r_sec$hi)
age_source <- case_when(!is.na(r_div$lo) ~ "division",
                        !is.na(r_sec$lo) ~ "section",
                        TRUE ~ NA_character_)

# ---- Sex ---------------------------------------------------------------------
# Only taken from what the page says; otherwise NA. (In some years the `sex`
# column holds place-within-sex numbers, which are ignored here.)
sex_from_label <- function(x) {
  x <- str_to_upper(str_squish(coalesce(x, "")))
  case_when(
    str_detect(x, "^(FEMALE|WOMEN|WOMAN)\\b")  ~ "F",
    str_detect(x, "^(MALE|MEN|MAN)\\b")        ~ "M",
    str_detect(x, "^F(ELITE|[0-9*])")          ~ "F",
    str_detect(x, "^M(ELITE|[0-9*])")          ~ "M",
    TRUE                                       ~ NA_character_
  )
}
sx      <- str_to_upper(str_squish(coalesce(d$sex, "")))
s_col   <- case_when(sx %in% c("M", "MALE") ~ "M", sx %in% c("F", "FEMALE") ~ "F",
                     TRUE ~ NA_character_)
s_div   <- sex_from_label(d$division)
s_sec   <- sex_from_label(d$section)
sex_clean  <- coalesce(s_col, s_div, s_sec)
sex_source <- case_when(!is.na(s_col) ~ "sex column",
                        !is.na(s_div) ~ "division",
                        !is.na(s_sec) ~ "section",
                        TRUE ~ NA_character_)

# ---- Assemble, flag duplicates, mark model-ready rows -------------------------
name_key <- str_to_upper(str_squish(
  coalesce(na_if(str_squish(d$name), ""),
           str_c(d$first_name, d$last_name, sep = " "))))

d <- d |>
  mutate(
    year = as.integer(year),
    time_sec = time_sec, time_flag = time_flag,
    age_num = age_num, age_lo = age_lo, age_hi = age_hi, age_source = age_source,
    sex_clean = sex_clean, sex_source = sex_source,
    .k    = if_else(!is.na(name_key) & name_key != "",
                    paste(year, name_key, time_sec, age_num), NA_character_),
    .info = (!is.na(age_num)) + (!is.na(age_lo)) + (!is.na(sex_clean))
  ) |>
  group_by(.k) |>
  # among repeat listings, keep the one with the most usable info
  mutate(dup_in_year = !is.na(.k) & row_number(desc(.info)) > 1) |>
  ungroup() |>
  mutate(model_ready = time_flag == "ok" & !is.na(sex_clean) &
           (!is.na(age_num) | !is.na(age_lo)) & !dup_in_year) |>
  select(-.k, -.info) |>
  relocate(year, time_sec, time_flag, age_num, age_lo, age_hi, age_source,
           sex_clean, sex_source, dup_in_year, model_ready)

write_csv(d, "waikiki_rws_results_clean.csv", na = "NA")

# ---- Checks ------------------------------------------------------------------
# 1. Coverage by year: which years have what.
d |>
  group_by(year) |>
  summarise(rows = n(),
            model_ready = sum(model_ready),
            time_ok     = sum(time_flag == "ok"),
            exact_age   = sum(!is.na(age_num)),
            age_group   = sum(!is.na(age_lo)),
            sex_known   = sum(!is.na(sex_clean)),
            dups        = sum(dup_in_year)) |>
  print(n = Inf)

# 2. Time parsing: any times that did not parse?
d |> filter(time_flag != "ok") |> count(time_flag) |> print()

# 3. Fastest parsed time per year vs. known winners' times (in seconds):
#    1970 = 3323, 1972 = 2629, 1987 = 3073, 1988 = 2732, 1989 = 3013, 1990 = 3016
d |>
  filter(time_flag == "ok", year %in% c(1970, 1972, 1987:1990)) |>
  group_by(year) |>
  summarise(fastest_sec = min(time_sec)) |>
  print()

# 1991 rows with no sex: what do the sex/division columns hold?
d |> filter(year == 1991, is.na(sex_clean)) |> count(sex, division, section, sort = TRUE) |> print(n = 15)

# what the unusable times look like
d |> filter(time_flag != "ok") |> count(year, time_flag, time, sort = TRUE) |> print(n = 30)

# divisions with no age group in 2011-2012
d |> filter(year %in% 2011:2012, is.na(age_lo)) |> count(year, division, sort = TRUE) |> print(n = 20)

d |> filter(year == 2009, time_flag != "ok") |>
  select(place, name, section, division, time) |> print(n = 20)

d |> filter(year == 2009) |>
  mutate(block = with(rle(section), rep(seq_along(lengths), lengths))) |>
  group_by(block, section) |>
  summarise(n = n(), median_min = round(median(time_sec, na.rm = TRUE) / 60, 1), .groups = "drop") |>
  print(n = Inf)

d |> filter(year %in% 2013:2014, time_flag != "ok") |>
  select(year, place, first_name, last_name, section, division, time) |>
  print(n = 15)