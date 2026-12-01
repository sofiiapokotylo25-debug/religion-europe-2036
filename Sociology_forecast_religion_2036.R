library(dplyr)
library(tibble)

# 1. Діапазони прогнозу на 2036 рік для спільних когорт (belonging та practice)
range_2036 <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    n_1996 = n[S020 == 1996],
    n_2005 = n[S020 == 2005],
    b_1996 = no_belong[S020 == 1996],
    b_2005 = no_belong[S020 == 2005],
    p_1996 = rare_practice[S020 == 1996],
    p_2005 = rare_practice[S020 == 2005],
    .groups = "drop"
  ) %>%
  mutate(
    cohort = as.character(cohort),
    dt = 2036 - 2005,
    sb = (b_2005 - b_1996) / (2005 - 1996),
    sp = (p_2005 - p_1996) / (2005 - 1996),
    
    # Базовий лінійний прогноз і діапазон чутливості нахилу (+/- 0.35 в.п./рік)
    b_mid = pmin(pmax(b_2005 + sb * dt, 0), 100),
    b_low = pmin(pmax(b_2005 + (sb - 0.35) * dt, 0), 100),
    b_high = pmin(pmax(b_2005 + (sb + 0.35) * dt, 0), 100),
    
    p_mid = pmin(pmax(p_2005 + sp * dt, 0), 100),
    p_low = pmin(pmax(p_2005 + (sp - 0.35) * dt, 0), 100),
    p_high = pmin(pmax(p_2005 + (sp + 0.35) * dt, 0), 100),
    
    belong_2036_range = sprintf("%.1f%% (%.1f–%.1f%%)", b_mid, pmin(b_low, b_high), pmax(b_low, b_high)),
    prac_2036_range   = sprintf("%.1f%% (%.1f–%.1f%%)", p_mid, pmin(p_low, p_high), pmax(p_low, p_high))
  ) %>%
  select(cohort, n_1996, n_2005, belong_2036_range, prac_2036_range)

print(range_2036, n = Inf, width = Inf)

# 2. Рівень believing (F050 == 1, за наявності у хвилі 1996 року) як орієнтир для сценарного діапазону
believing_1996 <- fi_clean %>%
  filter(S020 == 1996, !is.na(cohort), !is.na(F050), F050 >= 0) %>%
  mutate(believes = ifelse(F050 == 1, 100, 0)) %>%
  group_by(cohort) %>%
  summarise(
    n_1996 = n(),
    believes_1996_pct = round(mean(believes, na.rm = TRUE), 1),
    .groups = "drop"
  )

print(believing_1996, n = Inf)
