library(dplyr)
library(tidyr)
library(stringr)

# --- load your CSVs (change paths if needed) ---
exposure_nasional <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/exposure_nasional.csv",
                              stringsAsFactors = FALSE)
claims_nasional   <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/claims_nasional.csv",
                              stringsAsFactors = FALSE)

# ensure segmen is character and enforce ordering to match Excel indexing
seg_order <- c("PBI", "PPU", "Mandiri")
exposure_nasional <- exposure_nasional %>% mutate(segmen = as.character(segmen)) %>%
  mutate(segmen = factor(segmen, levels = seg_order))
claims_nasional   <- claims_nasional   %>% mutate(segmen = as.character(segmen)) %>%
  mutate(segmen = factor(segmen, levels = seg_order))

# pivot to long and clean year column
exposure_long <- exposure_nasional %>%
  pivot_longer(cols = -segmen, names_to = "year", values_to = "exposure") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

claims_long <- claims_nasional %>%
  pivot_longer(cols = -segmen, names_to = "year", values_to = "claims") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}")))

# merge and compute X_ij = claim / exposure
df <- claims_long %>%
  inner_join(exposure_long, by = c("segmen", "year")) %>%
  mutate(X = claims / exposure) %>%
  arrange(segmen, year)

# --- per-group (segmen) aggregated quantities used in Excel ---
group_stats <- df %>%
  group_by(segmen) %>%
  summarise(
    # total exposure m_i (Excel: m1, m2, m3)
    m_i = sum(exposure, na.rm = TRUE),
    # weighted group mean Xbar_i (Excel: xbar1, xbar2, xbar3)
    Xbar_i = sum(exposure * X, na.rm = TRUE) / sum(exposure, na.rm = TRUE),
    # number of years (k, expected 3)
    k = n(),
    .groups = "drop"
  ) %>%
  arrange(segmen)   # keep PBI, PPU, Mandiri order

# --- compute v_i exactly like Excel: v_i = (1/(k-1)) * sum_j m_ij * (X_ij - Xbar_i)^2 ---
vi <- df %>%
  left_join(group_stats %>% select(segmen, Xbar_i), by = "segmen") %>%
  group_by(segmen) %>%
  summarise(
    k = n(),
    # sum_j m_ij * (X_ij - Xbar_i)^2
    sum_mij_dev2 = sum(exposure * (X - unique(Xbar_i))^2, na.rm = TRUE),
    v_i = ifelse(n() > 1, (1 / (n() - 1)) * sum_mij_dev2, NA_real_),
    .groups = "drop"
  ) %>%
  arrange(segmen)

# merge back
group_stats <- group_stats %>% left_join(vi %>% select(segmen, v_i), by = "segmen")

# Excel's v: (1/4)*(2*v1 + v2 + v3)
# (this mirrors the explicit Excel cell formula you pasted)
v_vec <- group_stats$v_i
if (length(v_vec) != 3) stop("Expected exactly 3 segmen rows (PBI, PPU, Mandiri).")
v_excel <- (2 * v_vec[1] + v_vec[2] + v_vec[3]) / 4

# overall weighted mean Xbar (Excel xbar)
Xbar_overall <- sum(group_stats$m_i * group_stats$Xbar_i) / sum(group_stats$m_i)

# m total and denominator components for a_hat using Excel formula:
m_total <- sum(group_stats$m_i)
sum_mi2  <- sum(group_stats$m_i^2)

# numerator for a_hat: sum m_i (Xbar_i - Xbar)^2 - 2 * v   (G-1 = 2, so subtract 2*v)
numerator_a <- sum(group_stats$m_i * (group_stats$Xbar_i - Xbar_overall)^2) - 2 * v_excel

# denominator for a_hat: m / (m^2 - sum m_i^2) structure per Excel
denom_a_term <- (m_total^2 - sum_mi2)
if (denom_a_term == 0) stop("Denominator for a_hat is zero (m^2 - sum m_i^2 == 0)")

a_hat_excel <- (m_total / denom_a_term) * numerator_a
if (a_hat_excel < 0) a_hat_excel <- 0

# Z_i per Excel: Z_i = m_i / (m_i + v / a_hat)
group_stats <- group_stats %>%
  mutate(
    v_excel = v_excel,
    a_hat = a_hat_excel,
    Z = ifelse(a_hat == 0, 0, m_i / (m_i + v_excel / a_hat)),
    cred_premium = Z * Xbar_i + (1 - Z) * Xbar_overall
  )

# Print intermediates (so you can compare with Excel cells)
cat("=== intermediate values (compare with Excel) ===\n")
print(group_stats %>% select(segmen, m_i, Xbar_i, v_i))
cat("\nv1, v2, v3 (Excel-style):\n"); print(v_vec)
cat("\nv (Excel formula) = (2*v1+v2+v3)/4:\n"); print(v_excel)
cat("\nXbar overall (Excel xbar):\n"); print(Xbar_overall)
cat("\nm_total and sum m_i^2:\n"); print(list(m_total = m_total, sum_mi2 = sum_mi2))
cat("\nnumerator_a, denom_a_term:\n"); print(list(numerator_a = numerator_a, denom_a_term = denom_a_term))
cat("\na_hat (Excel formula):\n"); print(a_hat_excel)
cat("\nZ per segmen (Excel formula):\n"); print(group_stats %>% select(segmen, Z))
cat("\ncredibility premiums (p_i):\n"); print(group_stats %>% select(segmen, Xbar_i, Z, cred_premium))

# Return structured result invisibly
invisible(list(
  df = df,
  group_stats = group_stats,
  v_vec = v_vec,
  v_excel = v_excel,
  Xbar_overall = Xbar_overall,
  a_hat_excel = a_hat_excel
))
