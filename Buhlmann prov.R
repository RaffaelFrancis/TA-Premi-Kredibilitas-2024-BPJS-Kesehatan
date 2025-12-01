library(dplyr)
library(tidyr)
library(stringr)

# --- Load data ---
exposure_prov <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/exposure_prov.csv",
                          stringsAsFactors = FALSE)
claims_prov   <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/claims_prov.csv",
                          stringsAsFactors = FALSE)

# ensure segmen is character
exposure_prov <- exposure_prov %>% mutate(segmen = as.character(segmen))
claims_prov   <- claims_prov   %>% mutate(segmen = as.character(segmen))

# Pivot to long and clean year
exposure_long_prov <- exposure_prov %>%
  pivot_longer(cols = -c(PSTV09, segmen), names_to = "year", values_to = "exposure") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

claims_long_prov <- claims_prov %>%
  pivot_longer(cols = -c(prov, segmen), names_to = "year", values_to = "claims") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

# Merge
df_prov <- claims_long_prov %>%
  inner_join(exposure_long_prov, 
             by = c("prov" = "PSTV09", "segmen", "year")) %>%
  mutate(claim_cost = claims / exposure)

# --- Function to compute Bühlmann for one provinsi ---
buhlmann_prov <- function(df_oneprov) {
  stats <- df_oneprov %>%
    group_by(segmen) %>%
    summarise(
      n_i    = n(),
      Xbar_i = mean(claim_cost, na.rm = TRUE),
      s2_i   = sum((claim_cost - mean(claim_cost, na.rm = TRUE))^2) / n(),
      .groups = "drop"
    )
  
  k_vec <- unique(stats$n_i)
  if (length(k_vec) != 1) {
    warning("Unequal number of years in prov ", unique(df_oneprov$prov), ": ", paste(k_vec, collapse = ", "))
  }
  k <- k_vec[1]
  
  mu_hat <- mean(stats$Xbar_i)
  V_hat  <- mean(stats$s2_i)
  a_hat  <- mean((stats$Xbar_i - mu_hat)^2) - V_hat / k
  if (a_hat < 0) a_hat <- 0
  
  Z <- ifelse(a_hat == 0, 0, k / (k + V_hat / a_hat))
  
  stats <- stats %>%
    mutate(
      Z = Z,
      cred_estimate = Z * Xbar_i + (1 - Z) * mu_hat
    )
  
  return(list(
    stats_by_segmen = stats,
    mu_hat = mu_hat,
    V_hat  = V_hat,
    a_hat  = a_hat,
    Z      = Z
  ))
}

# --- Apply per provinsi ---
results_prov <- df_prov %>%
  group_by(prov) %>%
  group_map(~ buhlmann_prov(.x), .keep = TRUE)

# Assign correct names based on group_keys()
prov_names <- df_prov %>%
  group_by(prov) %>%
  group_keys() %>%
  pull(prov)

# name the list with province codes
names(results_prov) <- unique(df_prov$prov)

# Example: access one province (say "Jawa Tengah")
results_prov[["Jawa Tengah"]]$stats_by_segmen








# vector of allowed province codes
valid_prov <- c(11,12,13,14,15,16,17,18,19,21,
                31,32,33,34,35,36,
                51,52,53,
                61,62,63,64,65,
                71,72,73,74,75,76,
                81,82,91,94)

# === helper function (same as before but returning only province summary) ===
buhlmann_summary <- function(df) {
  stats_by_segmen <- df %>%
    group_by(segmen) %>%
    summarise(
      n_i    = n(),
      Xbar_i = mean(claim_cost, na.rm = TRUE),
      s2_i   = sum((claim_cost - mean(claim_cost, na.rm = TRUE))^2) / n(),
      .groups = "drop"
    )
  
  k <- unique(stats_by_segmen$n_i)
  mu_hat <- mean(stats_by_segmen$Xbar_i)
  V_hat  <- mean(stats_by_segmen$s2_i)
  a_hat  <- mean((stats_by_segmen$Xbar_i - mu_hat)^2) - V_hat / k
  if (a_hat < 0) a_hat <- 0
  Z <- k / (k + V_hat / a_hat)
  
  tibble(
    mu_hat = mu_hat,
    V_hat  = V_hat,
    a_hat  = a_hat,
    Z      = Z
  )
}

# === compute for each provinsi ===
results_table <- df_prov %>%
  filter(prov %in% valid_prov) %>%
  group_by(prov) %>%
  group_map(~ buhlmann_summary(.x), .keep = TRUE)

# attach province names
prov_names <- df_prov %>%
  filter(prov %in% valid_prov) %>%
  group_by(prov) %>%
  group_keys() %>%
  pull(prov)

results_table <- bind_rows(results_table, .id = "row_id") %>%
  mutate(prov = prov_names) %>%
  select(prov, mu_hat, V_hat, a_hat, Z)

# === final clean table ===
results_table




























# === helper function returning per-segmen with cred premium ===
buhlmann_per_segmen <- function(df) {
  stats_by_segmen <- df %>%
    group_by(segmen) %>%
    summarise(
      n_i    = n(),
      Xbar_i = mean(claim_cost, na.rm = TRUE),
      s2_i   = sum((claim_cost - mean(claim_cost, na.rm = TRUE))^2) / n(),
      .groups = "drop"
    )
  
  k <- unique(stats_by_segmen$n_i)
  mu_hat <- mean(stats_by_segmen$Xbar_i)
  V_hat  <- mean(stats_by_segmen$s2_i)
  a_hat  <- mean((stats_by_segmen$Xbar_i - mu_hat)^2) - V_hat / k
  if (a_hat < 0) a_hat <- 0
  Z <- k / (k + V_hat / a_hat)
  
  stats_by_segmen %>%
    mutate(
      mu_hat = mu_hat,
      Z = Z,
      cred_premium = Z * Xbar_i + (1 - Z) * mu_hat
    ) %>%
    select(segmen, Xbar_i, mu_hat, Z, cred_premium)
}

# === apply to all provinsi ===
cred_premium_table <- df_prov %>%
  filter(prov %in% valid_prov) %>%
  group_by(prov) %>%
  group_map(~ buhlmann_per_segmen(.x), .keep = TRUE)

# attach provinsi codes
prov_names <- df_prov %>%
  filter(prov %in% valid_prov) %>%
  group_by(prov) %>%
  group_keys() %>%
  pull(prov)

cred_premium_table <- bind_rows(cred_premium_table, .id = "row_id") %>%
  mutate(prov = rep(prov_names, each = 3)) %>%
  select(prov, segmen, Xbar_i, mu_hat, Z, cred_premium)

# === final 34x3 table ===
cred_premium_table

write.csv(cred_premium_table, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/buhl_prov.csv", row.names = FALSE)
write.csv(results_table, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/param_buhl_prov.csv", row.names = FALSE)

