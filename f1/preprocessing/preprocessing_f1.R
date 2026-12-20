
# ==================================================
# FORMULA 1 - 2024 DATA COLLECTION AND PREPROCESSING
# ==================================================

install.packages(c(
  "httr",
  "jsonlite",
  "dplyr",
  "purrr",
  "readr",
  "tibble",
  "stringr",
  "tidyr"
))

library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(readr)
library(tibble)
library(stringr)
library(tidyr)


# --------------------------------------------------
# 1. API FUNCTION
# --------------------------------------------------

base_url <- "https://api.openf1.org/v1"

get_openf1 <- function(endpoint, params = list()) {

  url <- paste0(base_url, "/", endpoint)

  response <- httr::RETRY(
    "GET",
    url,
    query = params,
    times = 6,
    pause_base = 2,
    pause_cap = 60,
    terminate_on = c(400, 401, 403, 404)
  )

  httr::stop_for_status(response)

  data <- jsonlite::fromJSON(
    httr::content(response, "text"),
    flatten = TRUE
  )

  Sys.sleep(2.2)

  tibble::as_tibble(data)
}


# --------------------------------------------------
# 2. GET ALL 2024 RACE SESSIONS
# --------------------------------------------------

sessions <- get_openf1(
  "sessions",
  list(year = 2024)
) %>%
  filter(
    session_type == "Race",
    session_name == "Race"
  ) %>%
  distinct(session_key, .keep_all = TRUE) %>%
  arrange(date_start)

print(
  sessions %>%
    select(session_key, country_name, circuit_short_name)
)


# --------------------------------------------------
# 3. DOWNLOAD DATA
# --------------------------------------------------

laps_list <- list()
pit_list <- list()
rc_list <- list()
stints_list <- list()
drivers_list <- list()

for (i in seq_len(nrow(sessions))) {

  sk <- sessions$session_key[i]

  message(
    "Downloading: ",
    sessions$country_name[i],
    " (", i, "/", nrow(sessions), ")"
  )

  laps_list[[i]] <- get_openf1(
    "laps",
    list(session_key = sk)
  )

  pit_list[[i]] <- get_openf1(
    "pit",
    list(session_key = sk)
  )

  rc_list[[i]] <- get_openf1(
    "race_control",
    list(session_key = sk)
  )

  stints_list[[i]] <- get_openf1(
    "stints",
    list(session_key = sk)
  )

  drivers_list[[i]] <- get_openf1(
    "drivers",
    list(session_key = sk)
  )
}

laps <- bind_rows(laps_list)
pits <- bind_rows(pit_list)
race_control <- bind_rows(rc_list)
stints <- bind_rows(stints_list)


# --------------------------------------------------
# 4. SAVE ORIGINAL DATA
# --------------------------------------------------

dir.create(
  "f1/preprocessing/partial_datasets",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  laps,
  "f1/preprocessing/partial_datasets/laps_2024_raw.csv"
)

write_csv(
  pits,
  "f1/preprocessing/partial_datasets/pit_2024.csv"
)

write_csv(
  race_control,
  "f1/preprocessing/partial_datasets/race_control_2024.csv"
)

write_csv(
  stints,
  "f1/preprocessing/partial_datasets/stints_2024.csv"
)


# --------------------------------------------------
# 5. IDENTIFY SAFETY CAR / VSC LAPS
# --------------------------------------------------

get_sc_laps <- function(rc) {

  events <- bind_rows(

    # Safety Car / Virtual Safety Car
    rc %>%
      filter(category == "SafetyCar") %>%
      transmute(
        date,
        lap_number,
        event = case_when(
          str_detect(
            toupper(coalesce(message, "")),
            "DEPLOYED"
          ) ~ "START",

          str_detect(
            toupper(coalesce(message, "")),
            "ENDING|IN THIS LAP"
          ) ~ "END",

          TRUE ~ NA_character_
        )
      ),

    # Red flags interrupt an active Safety Car period
    rc %>%
      filter(flag == "RED") %>%
      transmute(
        date,
        lap_number,
        event = "RED"
      )

  ) %>%
    filter(!is.na(event), !is.na(lap_number)) %>%
    arrange(date)

  if (nrow(events) == 0) return(integer(0))

  excluded <- integer(0)
  active_start <- NA_integer_

  for (i in seq_len(nrow(events))) {

    lap <- events$lap_number[i]
    event <- events$event[i]

    if (event == "START") {

      if (!is.na(active_start) && lap > active_start) {
        excluded <- c(
          excluded,
          seq(active_start, lap - 1)
        )
      }

      active_start <- lap
    }

    if (event %in% c("END", "RED") &&
        !is.na(active_start)) {

      excluded <- c(
        excluded,
        seq(active_start, lap)
      )

      active_start <- NA_integer_
    }
  }

  # If the period is still active, extend it to the last recorded lap
  if (!is.na(active_start)) {

    max_lap <- max(rc$lap_number, na.rm = TRUE)

    if (active_start <= max_lap) {
      excluded <- c(
        excluded,
        seq(active_start, max_lap)
      )
    }
  }

  sort(unique(excluded))
}


# --------------------------------------------------
# 6. IDENTIFY YELLOW / RED FLAG LAPS
# --------------------------------------------------

flagged <- race_control %>%
  filter(
    flag %in% c("YELLOW", "DOUBLE YELLOW", "RED")
  ) %>%
  filter(!is.na(lap_number))


# Track / sector flags: apply to all drivers
global_flags <- flagged %>%
  filter(scope %in% c("Track", "Sector")) %>%
  distinct(session_key, lap_number) %>%
  mutate(global_flag = TRUE)


# Driver-specific flags
driver_flags <- flagged %>%
  filter(
    scope == "Driver",
    !is.na(driver_number)
  ) %>%
  distinct(
    session_key,
    lap_number,
    driver_number
  ) %>%
  mutate(driver_flag = TRUE)


# --------------------------------------------------
# 7. BUILD SAFETY CAR LAP TABLE
# --------------------------------------------------

sc_flags <- map_dfr(
  unique(race_control$session_key),
  function(sk) {

    rc <- race_control %>%
      filter(session_key == sk)

    tibble(
      session_key = sk,
      lap_number = get_sc_laps(rc),
      safety_car = TRUE
    )
  }
)


# --------------------------------------------------
# 8. TYRE INFORMATION
# --------------------------------------------------

# Expand each stint into individual laps

tyre_laps <- stints %>%
  filter(
    !is.na(lap_start),
    !is.na(lap_end)
  ) %>%
  mutate(
    lap_number = map2(
      lap_start,
      lap_end,
      ~ seq(.x, .y)
    )
  ) %>%
  unnest(lap_number) %>%
  mutate(
    tyre_age = tyre_age_at_start +
      lap_number - lap_start
  ) %>%
  select(
    session_key,
    driver_number,
    lap_number,
    compound,
    tyre_age,
    stint_number
  )


# RED FLAG / RESTART LAPS exceptions (manually identified)

red_flag_laps <- tribble(
  ~session_key, ~lap_number,
  9496, 2,   # Japan: red flag interruption
  9496, 3,   # Japan: restart lap
  9523, 2,   # Monaco: restart lap
  9636, 32,  # Brazil: red flag lap
  9636, 33   # Brazil: interruption / restart
)


# --------------------------------------------------
# 9. CLEAN DATASET
# --------------------------------------------------

laps_clean <- laps %>%

  # Remove missing lap times
  filter(!is.na(lap_duration)) %>%

  # Remove out-laps
  filter(is_pit_out_lap == FALSE) %>%

  # Remove pit-stop laps
  anti_join(
    pits %>%
      distinct(
        session_key,
        driver_number,
        lap_number
      ),
    by = c(
      "session_key",
      "driver_number",
      "lap_number"
    )
  ) %>%

  # Remove Safety Car / VSC laps
  anti_join(
    sc_flags,
    by = c("session_key", "lap_number")
  ) %>%

  # Remove laps affected by track / sector flags
  anti_join(
    global_flags,
    by = c("session_key", "lap_number")
  ) %>%

  # Remove driver-specific flagged laps
  anti_join(
    driver_flags,
    by = c(
      "session_key",
      "driver_number",
      "lap_number"
    )
  ) %>%

  # Add tyre information
  left_join(
    tyre_laps,
    by = c(
      "session_key",
      "driver_number",
      "lap_number"
    )
  ) %>%

  # Remove red flag / restart laps
  anti_join(
    red_flag_laps,
    by = c("session_key", "lap_number")
  ) %>%

  # Add circuit name
  left_join(
    sessions %>%
      select(
        session_key,
        circuit_short_name
      ),
    by = "session_key"
  )


# --------------------------------------------------
# 10. ADD DRIVER AND CONSTRUCTOR INFORMATION
# --------------------------------------------------

drivers <- bind_rows(drivers_list) %>%
  select(
    session_key,
    driver_number,
    name_acronym,
    full_name,
    team_name,
    team_colour
  ) %>%
  distinct(
    session_key,
    driver_number,
    .keep_all = TRUE
  ) %>%
  rename(
    driver = name_acronym,
    constructor = team_name
  )

# Create one unique color for each constructor
constructors <- drivers %>%
  select(constructor, team_colour) %>%
  distinct() %>%
  group_by(constructor) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(
    team_color = if_else(
      !is.na(team_colour) &
        !str_starts(team_colour, "#"),
      paste0("#", team_colour),
      team_colour
    )
  ) %>%
  select(constructor, team_color)

# Check that each constructor has only one color
constructors %>%
  count(constructor) %>%
  filter(n > 1)

# Add driver information
laps_clean <- laps_clean %>%
  left_join(
    drivers %>%
      select(
        session_key,
        driver_number,
        driver,
        full_name,
        constructor
      ),
    by = c("session_key", "driver_number")
  ) %>%
  left_join(
    constructors,
    by = "constructor"
  )

# Save reference datasets
write_csv(
  drivers,
  "f1/preprocessing/partial_datasets/drivers_2024.csv"
)

write_csv(
  constructors,
  "f1/preprocessing/partial_datasets/constructors_2024.csv"
)

# --------------------------------------------------
# 11. CHECK DATASET
# --------------------------------------------------

# Check missing values
colSums(is.na(laps_clean))

# Check duplicate observations
laps_clean %>%
  count(
    session_key,
    driver_number,
    lap_number
  ) %>%
  filter(n > 1)

# Check tyre compounds
table(
  laps_clean$compound,
  useNA = "always"
)

# Check excluded out-laps
table(
  laps$is_pit_out_lap,
  useNA = "always"
)

# Number of laps per driver
laps_clean %>%
  count(driver, sort = TRUE)

# Number of laps per race
laps_clean %>%
  count(session_key, sort = TRUE)

# Check driver and constructor information
laps_clean %>%
  distinct(
    driver,
    full_name,
    constructor,
    team_color
  ) %>%
  arrange(constructor, driver)


# --------------------------------------------------
# 12. REMOVE UNNECESSARY VARIABLES
# --------------------------------------------------

laps_clean <- laps_clean %>%
  select(
    -duration_sector_1,
    -duration_sector_2,
    -duration_sector_3,
    -i1_speed,
    -i2_speed,
    -st_speed,
    -segments_sector_1,
    -segments_sector_2,
    -segments_sector_3,
    -is_pit_out_lap,
    -meeting_key
  ) %>%
  mutate(
    date_start = as.Date(date_start)
  )


# --------------------------------------------------
# 13. SAVE FINAL DATASET
# --------------------------------------------------

write_csv(
  laps_clean,
  "f1/F1_2024_clean.csv"
)


# --------------------------------------------------
# 14. CHECK RESULTS
# --------------------------------------------------

cat("Original laps:", nrow(laps), "\n")
cat("Clean laps:", nrow(laps_clean), "\n")

summary(laps_clean$lap_duration)


# --------------------------------------------------
# 15. IDENTIFY THE 20 SLOWEST LAPS
# --------------------------------------------------

slow_laps <- laps_clean %>%
  arrange(desc(lap_duration)) %>%
  select(
    circuit_short_name,
    driver,
    constructor,
    lap_number,
    lap_duration
  )

print(slow_laps, n = 30)
