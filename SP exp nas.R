# packages
library(dplyr)
library(tidyr)
library(tibble)

# ---------- 0) (Re)create summary_df & list_df if needed ----------
# Assumsi kolom: id, tahun, segmen, biaya
data <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/nk_fkr.csv",
                 stringsAsFactors = FALSE)

data <- data %>%
  filter(!is.na(segmen)) %>%
  mutate(segmen = as.numeric(as.character(segmen)),
         segmen = case_when(
           segmen %in% c(2, 3) ~ 2,
           segmen %in% c(4, 5) ~ 3,
           TRUE ~ segmen
         ),
         segmen = factor(segmen, levels = c(1,2,3), labels = c("Mandiri","PBI","PPU"))
  )

# summary per peserta per tahun+segmen (xi = total klaim per peserta per year)
summary_df <- data %>%
  group_by(tahun, segmen, id) %>%
  summarise(xi = sum(biaya, na.rm = TRUE), .groups = "drop")

# ensure all year x segment combos exist
years <- sort(unique(summary_df$tahun))
segments <- c("Mandiri","PBI","PPU")
keys <- expand.grid(tahun = years, segmen = segments, stringsAsFactors = FALSE) %>%
  arrange(tahun, segmen)

list_df <- lapply(seq_len(nrow(keys)), function(i) {
  yr <- keys$tahun[i]
  sg <- keys$segmen[i]
  df <- summary_df %>% filter(tahun == yr & as.character(segmen) == sg)
  if (nrow(df) == 0) {
    tibble(id = character(), xi = numeric(), tahun = yr, segmen = sg)
  } else {
    df %>% mutate(tahun = yr, segmen = sg)
  }
})
names(list_df) <- paste0("df_", keys$tahun, "_", keys$segmen)
# ---------- end recreate ----------

# ---------- 1) load exposure_nasional (jumlah peserta ALL, klaim & non-klaim) ----------
exposure_nasional <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/exposure_nasional.csv",
                              stringsAsFactors = FALSE)

# reshape exposure to long: segmen | tahun | exposure (numeric)
exp_long <- exposure_nasional %>%
  pivot_longer(cols = starts_with("X"), names_to = "col", values_to = "exposure") %>%
  mutate(tahun = as.numeric(sub("^X", "", col))) %>%
  select(segmen, tahun, exposure)

# ---------- 2) For each df compute: n_claimers, sum_xi, exposure (from exp_long), zeros_count ----------
df_info <- lapply(names(list_df), function(nm) {
  df <- list_df[[nm]]
  # extract tahun & segmen from the df (should be consistent)
  yr <- unique(df$tahun)
  sg <- unique(as.character(df$segmen))
  # handle empty df case where unique returns zero-length
  if (length(yr) == 0) yr <- as.numeric(sub("df_(\\d+)_.*", "\\1", nm))
  if (length(sg) == 0) sg <- sub("df_\\d+_(.*)$", "\\1", nm)
  n_claimers <- nrow(df)
  sum_xi <- if (n_claimers>0) sum(df$xi, na.rm = TRUE) else 0
  # lookup exposure (if missing, give NA)
  exp_row <- exp_long %>% filter(segmen == sg & tahun == yr)
  exposure_total <- if (nrow(exp_row)==1) exp_row$exposure else NA_real_
  zeros_count <- if (!is.na(exposure_total)) pmax(exposure_total - n_claimers, 0) else NA_real_
  list(name = nm, tahun = yr, segmen = sg, n_claimers = n_claimers,
       sum_xi = sum_xi, exposure = exposure_total, zeros = zeros_count,
       df = df)
})

# make tidy table
info_tbl <- tibble(
  df_name = sapply(df_info, `[[`, "name"),
  tahun = sapply(df_info, `[[`, "tahun"),
  segmen = sapply(df_info, `[[`, "segmen"),
  n_claimers = as.integer(sapply(df_info, `[[`, "n_claimers")),
  sum_xi = as.numeric(sapply(df_info, `[[`, "sum_xi")),
  exposure = as.numeric(sapply(df_info, `[[`, "exposure")),
  zeros = as.numeric(sapply(df_info, `[[`, "zeros"))
)

# ---------- 3) compute global totals and xbar including zeros ----------
total_sum_xi <- sum(info_tbl$sum_xi, na.rm = TRUE)
total_exposure <- sum(info_tbl$exposure, na.rm = TRUE)   # this is N (claimers + non-claimers)
xbar_total <- total_sum_xi / total_exposure

# ---------- 4) compute SS: for each df sum((xi - xbar)^2) + zeros*(0 - xbar)^2 ----------

# df_info is a list where each element stores df, segmen, tahun, and exposures
ss_components <- sapply(df_info, function(entry) {
  df <- entry$df
  
  # sum squared deviations for claimers
  ss_claimers <- if (nrow(df) > 0) sum((df$xi - xbar_total)^2, na.rm = TRUE) else 0
  
  # number of claimers (those who appear in df)
  n_claimers <- nrow(df)
  
  # total exposures for that segmen-tahun
  N_total <- entry$exposure
  
  # number of non-claimers
  n_zeros <- N_total - n_claimers
  
  # contribution from non-claimers
  zeros_contrib <- n_zeros * (0 - xbar_total)^2
  
  # return total SS for that group
  ss_claimers + zeros_contrib
})

# total SS and sample variance
SS_total <- sum(ss_components, na.rm = TRUE)
total_exposure <- sum(sapply(df_info, function(e) e$exposure), na.rm = TRUE)
S2_hat <- SS_total / (total_exposure - 1)


# ---------- 5) compute Bühlmann-Straub semi-parametric estimates ----------
m_hat <- xbar_total
a_hat <- (S2_hat - m_hat^2) / 2
v_hat <- (S2_hat + m_hat^2) / 2

# guard: if a_hat <= 0, we cannot divide by zero; warn and treat carefully
if (a_hat <= 0) {
  warning("a_hat <= 0 (", round(a_hat,6), "). This means the between-risk variance estimate is non-positive.\n  z will be computed using a small positive epsilon to avoid division by zero.")
  a_for_z <- ifelse(a_hat == 0, 1e-8, a_hat)  # small fallback
} else {
  a_for_z <- a_hat
}

# ---------- 6) compute z for each SEGMENT using n_i = exposure in 2023 for that segmen ----------
# get exposures for 2023 per segment from exp_long
exp_2023 <- exp_long %>% filter(tahun == 2023) %>% select(segmen, exposure)
z_tbl <- exp_2023 %>%
  mutate(v = v_hat,
         a = a_hat,
         n_i = exposure,
         z = n_i / (n_i + (v / a_for_z)),
         note = ifelse(is.na(a_hat) | a_hat <= 0, "a_hat<=0; used epsilon", NA_character_))

# ---------- 7) output summary ----------
cat("=== Summary ===\n")
cat("Total exposure (N):", total_exposure, "\n")
cat("Total sum xi (claims sum):", total_sum_xi, "\n")
cat("xbar_total (m_hat):", xbar_total, "\n")
cat("S2_hat (sample variance):", S2_hat, "\n")
cat("a_hat:", a_hat, "\n")
cat("v_hat:", v_hat, "\n\n")

cat("z per segment (using exposure 2023):\n")
print(z_tbl)

# also print per-df summary (n_claimers, exposure, zeros, sum_xi, ss_component)
info_tbl2 <- info_tbl %>%
  mutate(ss_component = ss_components)
print(info_tbl2)

write.csv(z_tbl, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/semiexp_nas.csv", row.names = FALSE)






