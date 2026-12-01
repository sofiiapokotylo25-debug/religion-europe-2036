library(dplyr)

fi_trend <- trend_df %>%
  filter(
    as.character(COUNTRY_ALPHA) %in% c("FIN", "FI") |
      as.character(S003) == "246"
  )

cat("Рядків по Фінляндії:", nrow(fi_trend), "\n")
print(table(fi_trend$COUNTRY_ALPHA, fi_trend$S003, useNA = "ifany"))
print(table(fi_trend$S002VS, fi_trend$S020, useNA = "ifany"))

vars_fi <- intersect(c("F025", "F028", "F050", "X003", "X002"), names(fi_trend))
for (v in vars_fi) {
  cat("\n--- Змінна:", v, "---\n")
  if (v %in% c("X003", "X002")) {
    print(summary(fi_trend[[v]]))
  } else {
    print(table(fi_trend[[v]], useNA = "ifany"))
  }
}

fi_clean <- fi_trend %>%
  mutate(
    birth_year = ifelse(!is.na(X002) & X002 > 0, X002,
                        ifelse(!is.na(X003) & X003 > 0 & !is.na(S020), S020 - X003, NA_real_)),
    cohort = cut(
      birth_year,
      breaks = seq(1900, 2010, by = 10),
      right = FALSE,
      include.lowest = TRUE,
      dig.lab = 4
    ),
    belonging_clean = ifelse(!is.na(F025) & F025 >= 0, F025, NA_real_),
    practice_clean  = ifelse(!is.na(F028) & F028 >= 0, F028, NA_real_),
    believing_clean = ifelse(!is.na(F050) & F050 >= 0, F050, NA_real_)
  )

print(table(fi_clean$S020, fi_clean$cohort, useNA = "ifany"))

library(dplyr)
library(tidyr)

# 1. Очищення змінних і формування когорт
fi_clean <- fi_trend %>%
  mutate(
    age_clean = ifelse(!is.na(X003) & X003 >= 0, X003, NA_real_),
    byear_raw = ifelse(!is.na(X002) & X002 > 0, X002,
                       ifelse(!is.na(age_clean) & !is.na(S020), S020 - age_clean, NA_real_)),
    cohort = cut(
      byear_raw,
      breaks = seq(1900, 1990, by = 10),
      right = FALSE,
      include.lowest = TRUE,
      dig.lab = 4
    ),
    # Приклад бінарних індикаторів (за потреби адаптуй коди під кодову книгу)
    no_belong = ifelse(!is.na(F025) & F025 >= 0, ifelse(F025 == 0, 1, 0), NA_real_),
    # Частота відвідування богослужінь: наприклад, рідше/ніколи (коди 6-8 у F028) vs частіше
    low_practice = ifelse(!is.na(F028) & F028 >= 0, ifelse(F028 >= 6, 1, 0), NA_real_),
    believing_pos = ifelse(!is.na(F050) & F050 >= 0, ifelse(F050 == 1, 1, 0), NA_real_)
  )

# Перевіряємо наповненість когорт по роках хвиль
print(table(fi_clean$S020, fi_clean$cohort, useNA = "ifany"))

# 2. Агрегація по хвилях і когортах (для belonging та practice)
cohort_panel <- fi_clean %>%
  filter(!is.na(S020), !is.na(cohort)) %>%
  group_by(S020, cohort) %>%
  summarise(
    n = n(),
    no_belong_pct = mean(no_belong, na.rm = TRUE) * 100,
    low_practice_pct = mean(low_practice, na.rm = TRUE) * 100,
    .groups = "drop"
  )

print(cohort_panel, n = 40)

# 3. Back-cast перевірка для 2005 року (навчаємо лінійний тренд на 1981 та 1996 по когортах)
train_df <- cohort_panel %>% filter(S020 %in% c(1981, 1996), n >= 10)
actual_2005 <- cohort_panel %>% filter(S020 == 2005, n >= 10)

m_belong <- lm(no_belong_pct ~ S020 + cohort, data = train_df)

backcast_2005 <- actual_2005 %>%
  mutate(
    pred_no_belong_2005 = predict(m_belong, newdata = .),
    abs_error_pp = round(abs(no_belong_pct - pred_no_belong_2005), 2)
  ) %>%
  select(cohort, n, actual_2005 = no_belong_pct, pred_no_belong_2005, abs_error_pp) %>%
  mutate(actual_2005 = round(actual_2005, 2), pred_no_belong_2005 = round(pred_no_belong_2005, 2))

cat("\n--- Back-cast 2005 (no_belong_pct) ---\n")
print(backcast_2005)
cat("MAE (в.п.):", round(mean(backcast_2005$abs_error_pp, na.rm = TRUE), 2), "\n")

# 4. Прогноз на 2036 рік для наявних когорт (за трендом по хвилях)
m_belong_all <- lm(no_belong_pct ~ S020 + cohort, data = cohort_panel %>% filter(n >= 10))
m_pract_all  <- lm(low_practice_pct ~ S020 + cohort, data = cohort_panel %>% filter(n >= 10))

proj_2036 <- cohort_panel %>%
  filter(n >= 10) %>%
  distinct(cohort) %>%
  mutate(S020 = 2036) %>%
  mutate(
    proj_no_belong_2036 = round(predict(m_belong_all, newdata = .), 1),
    proj_low_practice_2036 = round(predict(m_pract_all, newdata = .), 1)
  )

cat("\n--- Прогноз на 2036 рік по когортах ---\n")
print(proj_2036)

library(dplyr)

# Фільтруємо когорти з n >= 15 у кожній із двох хвиль (1996 та 2005)
shared_cohorts <- cohort_fi %>%
  filter(S020 %in% c(1996, 2005), n >= 15) %>%
  count(cohort) %>%
  filter(n == 2) %>%
  pull(cohort)

panel_shared <- cohort_fi %>%
  filter(cohort %in% shared_cohorts) %>%
  mutate(cohort = droplevels(cohort))

# 1. Back-cast перевірка (оцінюємо нахил тренду 1996 -> 2005 та перевіряємо відновлення 1996 року)
backcast_tbl <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    belong_1996 = no_belong[S020 == 1996],
    belong_2005 = no_belong[S020 == 2005],
    slope_belong = (belong_2005 - belong_1996) / (2005 - 1996),
    backcast_1996 = belong_2005 + slope_belong * (1996 - 2005),
    err_belong_pp = abs(belong_1996 - backcast_1996),
    
    prac_1996 = rare_practice[S020 == 1996],
    prac_2005 = rare_practice[S020 == 2005],
    slope_prac = (prac_2005 - prac_1996) / (2005 - 1996),
    backcast_prac_1996 = prac_2005 + slope_prac * (1996 - 2005),
    err_prac_pp = abs(prac_1996 - backcast_prac_1996),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))

cat("--- Back-cast перевірка (1996) ---\n")
print(backcast_tbl)

# 2. Лінійна екстраполяція тренду на 2036 рік для спільних когорт + прогноз для [1980,1990] з 2005 року
proj_shared_2036 <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    b_2005 = no_belong[S020 == 2005],
    s_b = (no_belong[S020 == 2005] - no_belong[S020 == 1996]) / (2005 - 1996),
    p_2005 = rare_practice[S020 == 2005],
    s_p = (rare_practice[S020 == 2005] - rare_practice[S020 == 1996]) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    proj_2036_no_belong = round(pmin(pmax(b_2005 + s_b * (2036 - 2005), 0), 100), 1),
    proj_2036_rare_prac = round(pmin(pmax(p_2005 + s_p * (2036 - 2005), 0), 100), 1)
  ) %>%
  select(cohort, proj_2036_no_belong, proj_2036_rare_prac)

# Для когорти [1980,1990] є лише точка 2005 року (n = 130), тому без нахилу беремо базовий рівень 2005 року
c_1980s <- cohort_fi %>% filter(cohort == "[1980,1990]", S020 == 2005)
if (nrow(c_1980s) > 0) {
  proj_2036_all <- bind_rows(
    proj_shared_2036 %>% mutate(cohort = as.character(cohort)),
    tibble(
      cohort = "[1980,1990] (база 2005)",
      proj_2036_no_belong = round(c_1980s$no_belong[1], 1),
      proj_2036_rare_prac = round(c_1980s$rare_practice[1], 1)
    )
  )
} else {
  proj_2036_all <- proj_shared_2036
}

cat("\n--- Прогноз на 2036 рік по когортах Фінляндії ---\n")
print(proj_2036_all)

library(dplyr)
library(tibble)

# 1. Фільтруємо Фінляндію та очищаємо змінні
fi_clean <- trend_df %>%
  filter(
    as.character(COUNTRY_ALPHA) %in% c("FIN", "FI") |
      as.character(S003) == "246"
  ) %>%
  mutate(
    age_clean = ifelse(!is.na(X003) & X003 >= 0, X003, NA_real_),
    byear_raw = ifelse(!is.na(X002) & X002 > 0, X002,
                       ifelse(!is.na(age_clean) & !is.na(S020), S020 - age_clean, NA_real_)),
    cohort = cut(
      byear_raw,
      breaks = seq(1900, 1990, by = 10),
      right = FALSE,
      include.lowest = TRUE,
      dig.lab = 4
    ),
    belonging_clean = ifelse(!is.na(F025) & F025 >= 0, F025, NA_real_),
    practice_clean  = ifelse(!is.na(F028) & F028 >= 0, F028, NA_real_),
    no_belong_pct   = ifelse(!is.na(belonging_clean), ifelse(belonging_clean == 0, 100, 0), NA_real_),
    rare_practice_pct = ifelse(!is.na(practice_clean), ifelse(practice_clean >= 6, 100, 0), NA_real_)
  )

# 2. Агрегуємо по когортах для хвиль 1996 та 2005
cohort_fi <- fi_clean %>%
  filter(!is.na(S020), !is.na(cohort), S020 %in% c(1996, 2005)) %>%
  group_by(S020, cohort) %>%
  summarise(
    n = n(),
    no_belong = mean(no_belong_pct, na.rm = TRUE),
    rare_practice = mean(rare_practice_pct, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Когорти з n >= 15 в обох хвилях (1996 та 2005) для back-cast і тренду
shared_cohorts <- cohort_fi %>%
  filter(n >= 15) %>%
  count(cohort) %>%
  filter(n == 2) %>%
  pull(cohort)

panel_shared <- cohort_fi %>%
  filter(cohort %in% shared_cohorts) %>%
  mutate(cohort = droplevels(cohort))

# 4. Back-cast перевірка (відновлення рівня 1996 року за трендом 1996 -> 2005)
backcast_tbl <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    belong_1996 = no_belong[S020 == 1996],
    belong_2005 = no_belong[S020 == 2005],
    slope_belong = (belong_2005 - belong_1996) / (2005 - 1996),
    backcast_1996 = belong_2005 + slope_belong * (1996 - 2005),
    err_belong_pp = abs(belong_1996 - backcast_1996),
    
    prac_1996 = rare_practice[S020 == 1996],
    prac_2005 = rare_practice[S020 == 2005],
    slope_prac = (prac_2005 - prac_1996) / (2005 - 1996),
    backcast_prac_1996 = prac_2005 + slope_prac * (1996 - 2005),
    err_prac_pp = abs(prac_1996 - backcast_prac_1996),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))

cat("--- Back-cast перевірка (1996) ---\n")
print(backcast_tbl)

# 5. Прогноз на 2036 рік для спільних когорт + когорти [1980,1990] (база 2005)
proj_shared_2036 <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    b_2005 = no_belong[S020 == 2005],
    s_b = (no_belong[S020 == 2005] - no_belong[S020 == 1996]) / (2005 - 1996),
    p_2005 = rare_practice[S020 == 2005],
    s_p = (rare_practice[S020 == 2005] - rare_practice[S020 == 1996]) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    proj_2036_no_belong = round(pmin(pmax(b_2005 + s_b * (2036 - 2005), 0), 100), 1),
    proj_2036_rare_prac = round(pmin(pmax(p_2005 + s_p * (2036 - 2005), 0), 100), 1)
  ) %>%
  select(cohort, proj_2036_no_belong, proj_2036_rare_prac)

c_1980s <- cohort_fi %>% filter(cohort == "[1980,1990]", S020 == 2005)
if (nrow(c_1980s) > 0) {
  proj_2036_all <- bind_rows(
    proj_shared_2036 %>% mutate(cohort = as.character(cohort)),
    tibble(
      cohort = "[1980,1990] (база 2005)",
      proj_2036_no_belong = round(c_1980s$no_belong[1], 1),
      proj_2036_rare_prac = round(c_1980s$rare_practice[1], 1)
    )
  )
} else {
  proj_2036_all <- proj_shared_2036
}

cat("\n--- Прогноз на 2036 рік по когортах Фінляндії ---\n")
print(proj_2036_all)

library(dplyr)
library(tidyr)
library(ggplot2)

# Готуємо дані для графіка без приналежності (no_belong)
plot_df <- panel_shared %>%
  select(S020, cohort, value = no_belong) %>%
  mutate(type = "Факт (1996, 2005)")

proj_line_df <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    v_1996 = value_1996 <- value[S020 == 1996],
    v_2005 = value[S020 == 2005],
    slope = (v_2005 - v_1996) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    v_2036 = pmin(pmax(v_2005 + slope * (2036 - 2005), 0), 100)
  ) %>%
  select(cohort, `2005` = v_2005, `2036` = v_2036) %>%
  pivot_longer(cols = c(`2005`, `2036`), names_to = "year", values_to = "value") %>%
  mutate(S020 = as.numeric(year), type = "Прогноз (2005 -> 2036)")

ggplot() +
  geom_line(data = plot_df, aes(x = S020, y = value, color = cohort), linewidth = 1) +
  geom_point(data = plot_df, aes(x = S020, y = value, color = cohort), size = 2.5) +
  geom_line(
    data = proj_line_df,
    aes(x = S020, y = value, color = cohort),
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_point(data = proj_line_df %>% filter(S020 == 2036), aes(x = S020, y = value, color = cohort), shape = 17, size = 3) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Фінляндія: частка без релігійної приналежності (F025 == 0) по когортах",
    subtitle = "Суцільна лінія — дані 1996 та 2005 рр., пунктир — лінійна екстраполяція до 2036 р.",
    x = "Рік хвилі",
    y = "Частка, %",
    color = "Когорта"
  ) +
  theme_minimal()

library(dplyr)
library(tidyr)
library(ggplot2)

plot_df <- panel_shared %>%
  select(S020, cohort, value = no_belong) %>%
  mutate(type = "Факт (1996, 2005)")

proj_line_df <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    v_1996 = no_belong[S020 == 1996],
    v_2005 = no_belong[S020 == 2005],
    slope = (v_2005 - v_1996) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    v_2036 = pmin(pmax(v_2005 + slope * (2036 - 2005), 0), 100)
  ) %>%
  select(cohort, `2005` = v_2005, `2036` = v_2036) %>%
  pivot_longer(cols = c(`2005`, `2036`), names_to = "year", values_to = "value") %>%
  mutate(S020 = as.numeric(year), type = "Прогноз (2005 -> 2036)")

ggplot() +
  geom_line(data = plot_df, aes(x = S020, y = value, color = cohort), linewidth = 1) +
  geom_point(data = plot_df, aes(x = S020, y = value, color = cohort), size = 2.5) +
  geom_line(
    data = proj_line_df,
    aes(x = S020, y = value, color = cohort),
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_point(
    data = proj_line_df %>% filter(S020 == 2036),
    aes(x = S020, y = value, color = cohort),
    shape = 17,
    size = 3
  ) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Фінляндія: частка без релігійної приналежності (F025 == 0) по когортах",
    subtitle = "Суцільна лінія — дані 1996 та 2005 рр., пунктир — лінійна екстраполяція до 2036 р.",
    x = "Рік хвилі",
    y = "Частка, %",
    color = "Когорта"
  ) +
  theme_minimal()

library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Фактичні значення 1996 та 2005 років для спільних когорт (n >= 15 в обох хвилях)
prac_fact_df <- panel_shared %>%
  select(S020, cohort, value = rare_practice) %>%
  mutate(period = "Факт (1996, 2005)")

# 2. Лінійна екстраполяція тренду (1996 -> 2005) на 2036 рік
prac_proj_df <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    v_1996 = rare_practice[S020 == 1996],
    v_2005 = rare_practice[S020 == 2005],
    slope = (v_2005 - v_1996) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    v_2036 = pmin(pmax(v_2005 + slope * (2036 - 2005), 0), 100)
  ) %>%
  select(cohort, `2005` = v_2005, `2036` = v_2036) %>%
  pivot_longer(cols = c(`2005`, `2036`), names_to = "year", values_to = "value") %>%
  mutate(S020 = as.numeric(year), period = "Прогноз (2005 -> 2036)")

# 3. Побудова графіка
ggplot() +
  geom_line(
    data = prac_fact_df,
    aes(x = S020, y = value, color = cohort),
    linewidth = 1
  ) +
  geom_point(
    data = prac_fact_df,
    aes(x = S020, y = value, color = cohort),
    size = 2.5
  ) +
  geom_line(
    data = prac_proj_df,
    aes(x = S020, y = value, color = cohort),
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_point(
    data = prac_proj_df %>% filter(S020 == 2036),
    aes(x = S020, y = value, color = cohort),
    shape = 17,
    size = 3
  ) +
  scale_x_continuous(breaks = c(1996, 2005, 2020, 2036)) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(
    title = "Фінляндія: частка рідкої релігійної практики (F028 >= 6) по когортах",
    subtitle = "Суцільна лінія — фактичні хвилі 1996 та 2005 рр., пунктир — лінійний прогноз до 2036 р.",
    x = "Рік хвилі / прогнозу",
    y = "Частка респондентів",
    color = "Когорта народження"
  ) +
  theme_minimal()

library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Фактичні значення 1996 та 2005 років для спільних когорт (n >= 15 в обох хвилях)
prac_fact_df <- panel_shared %>%
  select(S020, cohort, value = rare_practice) %>%
  mutate(cohort = as.character(cohort))

# 2. Лінійна екстраполяція тренду (1996 -> 2005) на 2036 рік
prac_proj_df <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    v_1996 = rare_practice[S020 == 1996],
    v_2005 = rare_practice[S020 == 2005],
    slope = (v_2005 - v_1996) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    cohort = as.character(cohort),
    v_2036 = pmin(pmax(v_2005 + slope * (2036 - 2005), 0), 100)
  )

prac_seg_df <- prac_proj_df %>%
  select(cohort, `2005` = v_2005, `2036` = v_2036) %>%
  pivot_longer(cols = c(`2005`, `2036`), names_to = "year", values_to = "value") %>%
  mutate(S020 = as.numeric(year))

# 3. Окрема точка для когорти [1980,1990] у 2005 році (без лінійного нахилу)
c_1980s_df <- cohort_fi %>%
  filter(as.character(cohort) == "[1980,1990]", S020 == 2005, n >= 15) %>%
  transmute(
    cohort = "[1980,1990]",
    S020 = S020,
    value = rare_practice,
    label = paste0(round(rare_practice, 1), "% (2005)")
  )

# 4. Підписи значень на 2036 рік для спрогнозованих когорт
labels_2036_df <- prac_proj_df %>%
  transmute(
    cohort = cohort,
    S020 = 2036,
    value = v_2036,
    label = paste0(round(v_2036, 1), "%")
  )

# 5. Побудова графіка
ggplot() +
  geom_line(
    data = prac_fact_df,
    aes(x = S020, y = value, color = cohort),
    linewidth = 1
  ) +
  geom_point(
    data = prac_fact_df,
    aes(x = S020, y = value, color = cohort),
    size = 2.5
  ) +
  geom_line(
    data = prac_seg_df,
    aes(x = S020, y = value, color = cohort),
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_point(
    data = labels_2036_df,
    aes(x = S020, y = value, color = cohort),
    shape = 17,
    size = 3
  ) +
  geom_point(
    data = c_1980s_df,
    aes(x = S020, y = value, color = cohort),
    shape = 16,
    size = 3
  ) +
  geom_text(
    data = labels_2036_df,
    aes(x = S020, y = value, label = label, color = cohort),
    hjust = -0.15,
    vjust = 0.4,
    size = 3.3,
    show.legend = FALSE
  ) +
  geom_text(
    data = c_1980s_df,
    aes(x = S020, y = value, label = label, color = cohort),
    hjust = -0.15,
    vjust = 0.4,
    size = 3.3,
    show.legend = FALSE
  ) +
  coord_cartesian(xlim = c(1996, 2044), ylim = c(0, 100)) +
  scale_x_continuous(breaks = c(1996, 2005, 2020, 2036)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "Фінляндія: частка рідкої релігійної практики (F028 >= 6) по когортах",
    subtitle = "Суцільна лінія — 1996 та 2005 рр., пунктир — лінійний прогноз до 2036 р., коло — база 2005 р. для [1980,1990]",
    x = "Рік хвилі / прогнозу",
    y = "Частка респондентів",
    color = "Когорта народження"
  ) +
  theme_minimal()

library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Фактичні значення 1996 та 2005 років для спільних когорт (n >= 15 в обох хвилях)
belong_fact_df <- panel_shared %>%
  select(S020, cohort, value = no_belong) %>%
  mutate(cohort = as.character(cohort))

# 2. Лінійна екстраполяція тренду (1996 -> 2005) на 2036 рік
belong_proj_df <- panel_shared %>%
  group_by(cohort) %>%
  summarise(
    v_1996 = no_belong[S020 == 1996],
    v_2005 = no_belong[S020 == 2005],
    slope = (v_2005 - v_1996) / (2005 - 1996),
    .groups = "drop"
  ) %>%
  mutate(
    cohort = as.character(cohort),
    v_2036 = pmin(pmax(v_2005 + slope * (2036 - 2005), 0), 100)
  )

belong_seg_df <- belong_proj_df %>%
  select(cohort, `2005` = v_2005, `2036` = v_2036) %>%
  pivot_longer(cols = c(`2005`, `2036`), names_to = "year", values_to = "value") %>%
  mutate(S020 = as.numeric(year))

# 3. Окрема точка для когорти [1980,1990] у 2005 році (без лінійного нахилу)
c_1980s_belong_df <- cohort_fi %>%
  filter(as.character(cohort) == "[1980,1990]", S020 == 2005, n >= 15) %>%
  transmute(
    cohort = "[1980,1990]",
    S020 = S020,
    value = no_belong,
    label = paste0(round(no_belong, 1), "% (2005)")
  )

# 4. Підписи значень на 2036 рік для спрогнозованих когорт
labels_belong_2036_df <- belong_proj_df %>%
  transmute(
    cohort = cohort,
    S020 = 2036,
    value = v_2036,
    label = paste0(round(v_2036, 1), "%")
  )

# 5. Побудова графіка
ggplot() +
  geom_line(
    data = belong_fact_df,
    aes(x = S020, y = value, color = cohort),
    linewidth = 1
  ) +
  geom_point(
    data = belong_fact_df,
    aes(x = S020, y = value, color = cohort),
    size = 2.5
  ) +
  geom_line(
    data = belong_seg_df,
    aes(x = S020, y = value, color = cohort),
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_point(
    data = labels_belong_2036_df,
    aes(x = S020, y = value, color = cohort),
    shape = 17,
    size = 3
  ) +
  geom_point(
    data = c_1980s_belong_df,
    aes(x = S020, y = value, color = cohort),
    shape = 16,
    size = 3
  ) +
  geom_text(
    data = labels_belong_2036_df,
    aes(x = S020, y = value, label = label, color = cohort),
    hjust = -0.15,
    vjust = 0.4,
    size = 3.3,
    show.legend = FALSE
  ) +
  geom_text(
    data = c_1980s_belong_df,
    aes(x = S020, y = value, label = label, color = cohort),
    hjust = -0.15,
    vjust = 0.4,
    size = 3.3,
    show.legend = FALSE
  ) +
  coord_cartesian(xlim = c(1996, 2044), ylim = c(0, 100)) +
  scale_x_continuous(breaks = c(1996, 2005, 2020, 2036)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "Фінляндія: частка без релігійної приналежності (F025 == 0) по когортах",
    subtitle = "Суцільна лінія — 1996 та 2005 рр., пунктир — лінійний прогноз до 2036 р., коло — база 2005 р. для [1980,1990]",
    x = "Рік хвилі / прогнозу",
    y = "Частка респондентів",
    color = "Когорта народження"
  ) +
  theme_minimal()


library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

make_cohort_plot <- function(panel_df, full_df, metric_col, title_txt, y_lab_txt) {
  fact_df <- panel_df %>%
    select(S020, cohort, value = all_of(metric_col)) %>%
    mutate(cohort = as.character(cohort))
  
  proj_df <- panel_df %>%
    group_by(cohort) %>%
    summarise(
      v_1996 = .data[[metric_col]][S020 == 1996],
      v_2005 = .data[[metric_col]][S020 == 2005],
      slope = (v_2005 - v_1996) / (2005 - 1996),
      .groups = "drop"
    ) %>%
    mutate(
      cohort = as.character(cohort),
      v_2036 = pmin(pmax(v_2005 + slope * (2036 - 2005), 0), 100)
    )
  
  seg_df <- proj_df %>%
    select(cohort, `2005` = v_2005, `2036` = v_2036) %>%
    pivot_longer(cols = c(`2005`, `2036`), names_to = "year", values_to = "value") %>%
    mutate(S020 = as.numeric(year))
  
  c_1980s_df <- full_df %>%
    filter(as.character(cohort) == "[1980,1990]", S020 == 2005, n >= 15) %>%
    transmute(
      cohort = "[1980,1990]",
      S020 = S020,
      value = .data[[metric_col]],
      label = paste0(round(.data[[metric_col]], 1), "% (2005)")
    )
  
  labels_2036_df <- proj_df %>%
    transmute(
      cohort = cohort,
      S020 = 2036,
      value = v_2036,
      label = paste0(round(v_2036, 1), "%")
    )
  
  ggplot() +
    geom_line(data = fact_df, aes(x = S020, y = value, color = cohort), linewidth = 1) +
    geom_point(data = fact_df, aes(x = S020, y = value, color = cohort), size = 2.3) +
    geom_line(data = seg_df, aes(x = S020, y = value, color = cohort), linetype = "dashed", linewidth = 1) +
    geom_point(data = labels_2036_df, aes(x = S020, y = value, color = cohort), shape = 17, size = 2.8) +
    geom_point(data = c_1980s_df, aes(x = S020, y = value, color = cohort), shape = 16, size = 2.8) +
    geom_text(
      data = labels_2036_df,
      aes(x = S020, y = value, label = label, color = cohort),
      hjust = -0.15, vjust = 0.4, size = 3.1, show.legend = FALSE
    ) +
    geom_text(
      data = c_1980s_df,
      aes(x = S020, y = value, label = label, color = cohort),
      hjust = -0.15, vjust = 0.4, size = 3.1, show.legend = FALSE
    ) +
    coord_cartesian(xlim = c(1996, 2045), ylim = c(0, 100)) +
    scale_x_continuous(breaks = c(1996, 2005, 2020, 2036)) +
    scale_y_continuous(labels = function(x) paste0(x, "%")) +
    labs(
      title = title_txt,
      x = "Рік хвилі / прогнозу",
      y = y_lab_txt,
      color = "Когорта"
    ) +
    theme_minimal()
}

p_belong <- make_cohort_plot(
  panel_df = panel_shared,
  full_df = cohort_fi,
  metric_col = "no_belong",
  title_txt = "А. Без релігійної приналежності (F025 == 0)",
  y_lab_txt = "Частка респондентів"
)

p_prac <- make_cohort_plot(
  panel_df = panel_shared,
  full_df = cohort_fi,
  metric_col = "rare_practice",
  title_txt = "Б. Рідка практика (F028 >= 6)",
  y_lab_txt = NULL
)

panel_combined <- (p_belong + p_prac) +
  plot_layout(ncol = 2, guides = "collect") +
  plot_annotation(
    title = "Фінляндія: когортна динаміка та прогноз до 2036 року",
    subtitle = "Суцільна лінія — факти 1996 і 2005 рр., пунктир — лінійна екстраполяція до 2036 р., коло — база 2005 р. для [1980,1990]"
  ) &
  theme(legend.position = "bottom")

print(panel_combined)

# Альтернатива через gridExtra (якщо patchwork не встановлено):
# library(gridExtra)
# gridExtra::grid.arrange(p_belong, p_prac, ncol = 2)

library(dplyr)
library(tibble)

# 1. Вибірки 1996 та 2005 років для когорт з n >= 15 в обох хвилях
cohorts_both <- cohort_fi %>%
  filter(S020 %in% c(1996, 2005), n >= 15) %>%
  count(cohort) %>%
  filter(n == 2) %>%
  pull(cohort)

n_1996_tbl <- cohort_fi %>%
  filter(S020 == 1996, cohort %in% cohorts_both) %>%
  select(cohort, n_1996 = n, b_1996 = no_belong, p_1996 = rare_practice)

n_2005_tbl <- cohort_fi %>%
  filter(S020 == 2005, cohort %in% cohorts_both) %>%
  select(cohort, n_2005 = n, b_2005 = no_belong, p_2005 = rare_practice)

summary_shared <- inner_join(n_1996_tbl, n_2005_tbl, by = "cohort") %>%
  arrange(cohort) %>%
  mutate(
    slope_b = (b_2005 - b_1996) / (2005 - 1996),
    slope_p = (p_2005 - p_1996) / (2005 - 1996),
    b_2036_num = pmin(pmax(b_2005 + slope_b * (2036 - 2005), 0), 100),
    p_2036_num = pmin(pmax(p_2005 + slope_p * (2036 - 2005), 0), 100),
    `Когорта народження` = as.character(cohort),
    `n (1996)` = as.character(n_1996),
    `n (2005)` = as.character(n_2005),
    `Без приналежності 1996 (%)` = sprintf("%.1f", b_1996),
    `Без приналежності 2005 (%)` = sprintf("%.1f", b_2005),
    `Прогноз без приналежності 2036 (%)` = sprintf("%.1f", b_2036_num),
    `Рідка практика 1996 (%)` = sprintf("%.1f", p_1996),
    `Рідка практика 2005 (%)` = sprintf("%.1f", p_2005),
    `Прогноз рідкої практики 2036 (%)` = sprintf("%.1f", p_2036_num)
  ) %>%
  select(
    `Когорта народження`,
    `n (1996)`,
    `n (2005)`,
    `Без приналежності 1996 (%)`,
    `Без приналежності 2005 (%)`,
    `Прогноз без приналежності 2036 (%)`,
    `Рідка практика 1996 (%)`,
    `Рідка практика 2005 (%)`,
    `Прогноз рідкої практики 2036 (%)`
  )

# 2. Додаємо рядок для когорти [1980,1990] (база 2005 року, n = 130)
c_80s <- cohort_fi %>%
  filter(as.character(cohort) == "[1980,1990]", S020 == 2005)

if (nrow(c_80s) > 0) {
  n_96_80s <- cohort_fi %>%
    filter(as.character(cohort) == "[1980,1990]", S020 == 1996) %>%
    pull(n)
  n_96_val <- if (length(n_96_80s) > 0) as.character(n_96_80s[1]) else "0"
  
  row_80s <- tibble(
    `Когорта народження` = "[1980,1990]*",
    `n (1996)` = n_96_val,
    `n (2005)` = as.character(c_80s$n[1]),
    `Без приналежності 1996 (%)` = "—",
    `Без приналежності 2005 (%)` = sprintf("%.1f", c_80s$no_belong[1]),
    `Прогноз без приналежності 2036 (%)` = sprintf("— (база 2005: %.1f%%)", c_80s$no_belong[1]),
    `Рідка практика 1996 (%)` = "—",
    `Рідка практика 2005 (%)` = sprintf("%.1f", c_80s$rare_practice[1]),
    `Прогноз рідкої практики 2036 (%)` = sprintf("— (база 2005: %.1f%%)", c_80s$rare_practice[1])
  )
  report_table <- bind_rows(summary_shared, row_80s)
} else {
  report_table <- summary_shared
}

# 3. Вивід у консоль
print(report_table, n = Inf, width = Inf)
write.csv(report_table, "finland_cohorts_1996_2005_2036.csv", row.names = FALSE)

library(readr)
library(ggplot2)

# 1. Експорт зведеної таблиці у CSV (UTF-8 з BOM для коректного відкриття в Excel/Sheets)
write_excel_csv(
  report_table,
  file = "finland_cohorts_1996_2005_2036.csv"
)

# Альтернатива через базовий R:
# write.csv(report_table, file = "finland_cohorts_1996_2005_2036.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 2. Збереження об'єднаного графіка у PNG високої роздільної здатності (300 dpi)
ggsave(
  filename = "finland_cohorts_panel_2036.png",
  plot = panel_combined,
  width = 14,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 3. Перевірка, що обидва файли створено у робочій директорії
cat("Робоча директорія:", getwd(), "\n")
print(file.exists(c("finland_cohorts_1996_2005_2036.csv", "finland_cohorts_panel_2036.png")))

