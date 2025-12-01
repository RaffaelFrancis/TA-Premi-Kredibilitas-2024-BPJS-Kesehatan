library(dplyr)
library(tidyr)
library(stringr)  # for str_extract



# load your saved CSVs (change paths if needed)
exposure_nasional <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/exposure_nasional.csv",
                              stringsAsFactors = FALSE)
claims_nasional   <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/claims_nasional.csv",
                              stringsAsFactors = FALSE)

# ensure segmen is character
exposure_nasional <- exposure_nasional %>% mutate(segmen = as.character(segmen))
claims_nasional   <- claims_nasional   %>% mutate(segmen = as.character(segmen))

# Pivot to long and CLEAN the year column (extract 4-digit year)
exposure_long <- exposure_nasional %>%
  pivot_longer(cols = -segmen, names_to = "year", values_to = "exposure") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

claims_long <- claims_nasional %>%
  pivot_longer(cols = -segmen, names_to = "year", values_to = "claims") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

# sanity checks: if any year is NA, show problematic names
if (any(is.na(exposure_long$year))) {
  warning("Some exposure year names couldn't be parsed: ",
          paste(unique(exposure_long$year[is.na(exposure_long$year)]), collapse = ", "))
}
if (any(is.na(claims_long$year))) {
  warning("Some claims year names couldn't be parsed: ",
          paste(unique(claims_long$year[is.na(claims_long$year)]), collapse = ", "))
}

# Merge (use inner_join to ensure both claims+exposure exist)
df <- claims_long %>%
  inner_join(exposure_long, by = c("segmen", "year")) %>%
  mutate(claim_cost = claims / exposure)

# --- compute Xbar_i and population s^2 (divide by n, not n-1) ---
stats_by_segmen <- df %>%
  group_by(segmen) %>%
  summarise(
    n_i    = n(),                                # number of years present (expected 3)
    Xbar_i = mean(claim_cost, na.rm = TRUE),
    s2_i   = sum((claim_cost - mean(claim_cost, na.rm = TRUE))^2) / n(), # population variance
    .groups = "drop"
  )

# number of years k (if unequal years per segmen, you'll get a warning)
k_vec <- unique(stats_by_segmen$n_i)
if (length(k_vec) != 1) warning("Unequal numbers of years per segmen: ", paste(k_vec, collapse = ", "))
k <- k_vec[1]

# Bühlmann components copying your Excel logic
mu_hat <- mean(stats_by_segmen$Xbar_i)          # mean of Xbar_i
V_hat  <- mean(stats_by_segmen$s2_i)            # mean of s^2_i (population)
a_hat  <- mean((stats_by_segmen$Xbar_i - mu_hat)^2) - V_hat / k

# defensive: if rounding gives slight negative, set to zero as Excel users often do
if (a_hat < 0) a_hat <- 0

Z <- k / (k + V_hat / a_hat)   # k/(k + V/a)  (Excel: =3/(3 + H7/H8))

# add Z and credibility premium back to the stats table
stats_by_segmen <- stats_by_segmen %>%
  mutate(
    Z = Z,
    cred_estimate = Z * Xbar_i + (1 - Z) * mu_hat
  )

# Quick totals check (optional): sum across provinces check earlier
# exposure_check <- exposure_long %>% group_by(segmen) %>% summarise(total_exp = sum(exposure))
# claims_check   <- claims_long   %>% group_by(segmen) %>% summarise(total_clm = sum(claims))

# Final output
list(
  df = df,                          # merged per-segmen-per-year rows
  stats_by_segmen = stats_by_segmen,
  mu_hat = mu_hat,
  V_hat  = V_hat,
  a_hat  = a_hat,
  Z = Z
)
