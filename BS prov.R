library(dplyr)
library(tidyr)
library(stringr)

exposure_prov <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/exposure_prov.csv",
                          stringsAsFactors = FALSE)
claims_prov <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/claims_prov.csv",
                          stringsAsFactors = FALSE)

# --- clean exposure + claims first ---
exposure_long <- exposure_prov %>%
  rename(prov = PSTV09) %>%
  pivot_longer(cols = starts_with("X"), names_to = "year", values_to = "exposure") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

claims_long <- claims_prov %>%
  rename(prov = prov) %>%
  pivot_longer(cols = starts_with("X"), names_to = "year", values_to = "claims") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

# merge both
df_all <- claims_long %>%
  inner_join(exposure_long, by = c("prov", "segmen", "year")) %>%
  mutate(X = claims / exposure)

# --- function: Excel-style Bühlmann–Straub per province ---
buhlmann_straub_prov <- function(df_prov) {
  # weighted group mean + m_i
  group_stats <- df_prov %>%
    group_by(segmen) %>%
    summarise(
      m_i    = sum(exposure, na.rm = TRUE),
      Xbar_i = sum(exposure * X, na.rm = TRUE) / sum(exposure, na.rm = TRUE),
      k      = n(),
      .groups = "drop"
    ) %>%
    arrange(segmen)
  
  # v_i = (1/(k-1)) * sum_j m_ij (X_ij - Xbar_i)^2
  vi <- df_prov %>%
    left_join(group_stats %>% select(segmen, Xbar_i), by = "segmen") %>%
    group_by(segmen) %>%
    summarise(
      k = n(),
      sum_mij_dev2 = sum(exposure * (X - unique(Xbar_i))^2, na.rm = TRUE),
      v_i = ifelse(n() > 1, (1 / (n() - 1)) * sum_mij_dev2, NA_real_),
      .groups = "drop"
    ) %>%
    arrange(segmen)
  
  group_stats <- group_stats %>% left_join(vi %>% select(segmen, v_i), by = "segmen")
  
  # Excel-style v = (1/4)*(2*v1 + v2 + v3)
  v_vec <- group_stats$v_i
  if (length(v_vec) != 3) return(NULL)  # skip if incomplete segmen
  v_excel <- (2 * v_vec[1] + v_vec[2] + v_vec[3]) / 4
  
  # weighted overall mean
  Xbar_overall <- sum(group_stats$m_i * group_stats$Xbar_i) / sum(group_stats$m_i)
  
  # totals for a_hat
  m_total <- sum(group_stats$m_i)
  sum_mi2 <- sum(group_stats$m_i^2)
  
  numerator_a <- sum(group_stats$m_i * (group_stats$Xbar_i - Xbar_overall)^2) - 2 * v_excel
  denom_a <- (m_total^2 - sum_mi2)
  a_hat <- (m_total / denom_a) * numerator_a
  if (a_hat < 0) a_hat <- 0
  
  # Z_i and credibility premium per segmen
  group_stats <- group_stats %>%
    mutate(
      v_excel = v_excel,
      a_hat = a_hat,
      Z = ifelse(a_hat == 0, 0, m_i / (m_i + v_excel / a_hat)),
      cred_premium = Z * Xbar_i + (1 - Z) * Xbar_overall
    )
  
  list(
    group_stats = group_stats,
    v_excel = v_excel,
    Xbar_overall = Xbar_overall,
    a_hat = a_hat
  )
}

# --- loop over provinces ---
prov_results <- df_all %>%
  group_by(prov) %>%
  group_map(~ buhlmann_straub_prov(.x), .keep = TRUE)

names(prov_results) <- unique(df_all$prov)

# --- summary table: one row per province ---
summary_table <- bind_rows(lapply(names(prov_results), function(p) {
  res <- prov_results[[p]]
  if (is.null(res)) return(NULL)
  tibble(
    prov = p,
    v_excel = res$v_excel,
    Xbar_overall = res$Xbar_overall,
    a_hat = res$a_hat
  )
}))

# --- detailed table: cred premiums per province x segmen ---
cred_prem_table <- bind_rows(lapply(names(prov_results), function(p) {
  res <- prov_results[[p]]
  if (is.null(res)) return(NULL)
  res$group_stats %>%
    mutate(prov = p) %>%
    select(prov, segmen, Xbar_i, Z, cred_premium)
}))

# view results
summary_table
cred_prem_table

write.csv(cred_prem_table, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/bs_prov.csv", row.names = FALSE)
write.csv(summary_table, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/param_bs_prov.csv", row.names = FALSE)

