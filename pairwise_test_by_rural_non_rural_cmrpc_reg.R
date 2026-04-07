library(tidyverse)
library(arrow)
library(janitor)
library(gt)
library(paletteer)

# ------------------------------------------------------------
# Load data and join community types
# ------------------------------------------------------------

crashes_all <- read_parquet("data/crashes_2006_2025.parquet")
rural_areas <- read_csv("data/rural_areas.csv")

cmrpc_crashes_com_type <-  crashes_all |>
  mutate(
    CITY_TOWN_NAME_join = str_to_title(CITY_TOWN_NAME),
    CITY_TOWN_NAME_join = if_else(CITY_TOWN_NAME_join == "Gay Head/Aquinnah", "Aquinnah", CITY_TOWN_NAME_join)) |> 
  left_join(rural_areas, join_by(CITY_TOWN_NAME_join == municipality)) |> 
  filter(CITY_TOWN_NAME_join %in% c(rural_areas$municipality))

rm(crashes_all, rural_areas)
gc()

# ------------------------------------------------------------
# Code speeding/no speeding present based on Exceeded authorized speed limit
# ------------------------------------------------------------

#note, data with N/A Values are re-coded as no speeding/unknown.

cmrpc_crashes_com_type_speed <- cmrpc_crashes_com_type |> 
  mutate(
    speeding = case_when(
      str_detect(DRVR_CNTRB_CIRC_CL, "Exceeded authorized speed limit") ~ "speeding",
      str_detect(DRVR_CNTRB_CIRC_CL, "Driving too fast for conditions") ~ "speeding",
      str_detect(DRVR_CNTRB_CIRC_CL, "Operating vehicle in erratic, reckless, careless, negligent or aggressive manner") ~ "speeding",
      is.na(DRVR_CNTRB_CIRC_CL) ~ "no speeding or Unknown",
      .default = "no speeding or Unknown"
    ),
    injury_severity = case_when(
      MAX_INJR_SVRTY_CL %in% c(
        "Fatal injury (K)",
        "Non-fatal injury - Incapacitating",
        "Suspected Serious Injury (A)"
      ) ~ "Fatal & Serious Injury",
      MAX_INJR_SVRTY_CL %in% c(
        "Non-fatal injury - Non-incapacitating",
        "Suspected Minor Injury (B)",
        "Non-fatal injury - Possible",
        "Possible Injury (C)"
      ) ~ "Minor & Possible Injury",
      MAX_INJR_SVRTY_CL %in% c(
        "No injury",
        "No Apparent Injury (O)"
      ) ~ "No Injury",
      MAX_INJR_SVRTY_CL %in% c(
        "Not reported",
        "Unknown",
        "Not Applicable",
        "Reported but invalid",
        "Deceased not caused by crash"
      ) | is.na(MAX_INJR_SVRTY_CL) ~ "Unknown & Not Reported",
      .default = "Unknown & Not Reported"
    ) |> factor(levels = c(
      "Fatal & Serious Injury",
      "Minor & Possible Injury", 
      "No Injury",
      "Unknown & Not Reported"
    ))
  ) |> 
  select(CITY_TOWN_NAME_join, area_type, speeding, injury_severity,
         F_F_CLASS, DRVR_CNTRB_CIRC_CL, MAX_INJR_SVRTY_CL, YEAR, RPA_ABBR)



# ------------------------------------------------------------
# Group by community type and check basic proportions
# ------------------------------------------------------------

cmrpc_crashes_com_type_speed |> 
  group_by(area_type, speeding) |>
  summarise(
    crashes = n()
  ) |> 
  mutate(
    prop = crashes/sum(crashes)
  )


# ------------------------------------------------------------
# Pairwise proportion test — Rural vs. each other type
# ------------------------------------------------------------

cmrpc_summary_data <- cmrpc_crashes_com_type_speed |>
  group_by(area_type, speeding) |>
  summarise(crashes = n(), .groups = "drop") |>
  pivot_wider(names_from = speeding, values_from = crashes) |>
  clean_names() |> 
  group_by(area_type) |> 
  mutate(total = sum(no_speeding_or_unknown, speeding))

# Test Rural Towns against each other type
cmrpc_rural <- cmrpc_summary_data |> filter(area_type == "rural")
cmrpc_not_rural <- cmrpc_summary_data |> filter(area_type == "not rural")

#rural against all others
cmrpc_pairwise_tests <- cmrpc_not_rural |>
  rowwise() |>
  mutate(
    test = list(prop.test(
      x = c(cmrpc_rural$speeding, speeding),
      n = c(cmrpc_rural$total,    total)
    )),
    p_value  = test$p.value,
    rural_prop    = test$estimate[[1]],
    comparison_prop = test$estimate[[2]]
  ) |>
  select(area_type, rural_prop, comparison_prop, p_value) |>
  ungroup()

cmrpc_pairwise_tests

cmrpc_pairwise_tests <- cmrpc_pairwise_tests |>
  mutate(
        significant = p_value < 0.05
  )

z_test <- cmrpc_pairwise_tests |>
  select(area_type, comparison_prop, rural_prop, p_value, significant) |>
  mutate(area_type = if_else(area_type == "not rural", "Not Rural", area_type)) |> 
  gt() |>
  tab_header(
    title    = "Speeding-Related Crash Rates by Community Type",
    subtitle = "Pairwise comparison against Rural Towns"
  ) |>
  cols_label(
    area_type        = "Community Type",
    comparison_prop  = "Speeding Rate",
    rural_prop       = "Rural Towns Rate",
    p_value          = "p-value",
    significant      = "Significant"
  ) |>
  fmt_percent(
    columns  = c(comparison_prop, rural_prop),
    decimals = 1
  ) |>
  fmt_scientific(
    columns  = p_value
  ) |>
  fmt_tf(
    columns  = significant,
    tf_style = "yes-no"
  ) |>
  tab_footnote(
    footnote = "Source: MassDOT Crash Data 2006 - 2025"
  ) |>
  tab_spanner(
    label   = "Proportion of Crashes Involving Speeding",
    columns = c(comparison_prop, rural_prop)
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style     = cell_text(align = "center"),
    locations = cells_body()
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |> 
  tab_style(
    style     = cell_text(align = "center"),
    locations = list(cells_body(), cells_column_labels(), cells_column_spanners())
  ) |>
  tab_options(
    heading.title.font.size    = px(12),
    heading.subtitle.font.size = px(11),
    table.font.size            = px(11),
    footnotes.font.size        = px(9)
  )

gtsave(z_test, "z_test_table.png", 
       vwidth = 1950, vheight = 1050)

# ------------------------------------------------------------
# Proportions involving speeding over time
# ------------------------------------------------------------
cmrpc_crashes_com_type_speed |> 
  group_by(YEAR, area_type, speeding) |> 
  summarize(total_crashes = n()) |> 
  mutate(prop = total_crashes/sum(total_crashes))


crash_plot <- cmrpc_crashes_com_type_speed |> group_by(YEAR, area_type, speeding) |> 
  summarise(crashes = n()) |> 
  mutate(prop = crashes/sum(crashes)) |> 
  filter(speeding == "speeding") |> 
  arrange(desc(YEAR)) |> 
  ungroup() |> 
  ggplot(aes(x = YEAR, y = prop, color = area_type))+
  geom_line(linewidth = 1)+
  geom_smooth(method = "lm", se = FALSE, linewidth = .5, linetype = "dashed") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1.0),
    limits = c(0.05, NA),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_x_continuous(breaks = seq(2006, 2025, by = 2)) +
  scale_colour_paletteer_d("nationalparkcolors::Acadia") +
  labs(
    title    = "Figure 1: Speeding-Related Crash Rates by Community Type",
    subtitle = "Proportion of all crashes involving speeding, 2006–2025",
    x        = NULL,
    y        = "",
    color    = "",
    caption  = "Source: MassDOT crash data\nNote: Rural and Not Rural based on 2019 MA Rrural Policy plan"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(color = "grey20", size = 11),
    plot.caption     = element_text(color = "grey60", size = 9, hjust = 0),
    plot.caption.position = "plot",
    legend.position  = "bottom",
    legend.title     = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90"),
    axis.text        = element_text(color = "grey20"),
    plot.title.position = "plot"
  )

ggsave("crash_by_year_com_type.png", plot= crash_plot, width = 6.5, height = 3, dpi = 300)

# ------------------------------------------------------------
# Speed related by injury level
# ------------------------------------------------------------

#Speeding vs not speeding
cmrpc_crashes_com_type_speed |> 
  group_by(YEAR, area_type, speeding, injury_severity) |> 
  summarise(crashes = n()) |> 
  mutate(
    total = sum(crashes),
    prop = crashes/sum(crashes)) |> 
  filter(speeding == "speeding",
         injury_severity == "Fatal & Serious Injury",
         YEAR == 2016 | YEAR == 2025) |> 
  ungroup() |> 
  group_by(YEAR) |> 
  mutate(diff = prop[1] - prop[2])
  

#speeding vs not speeding by area type
cmrpc_crashes_com_type_speed |> 
  group_by(area_type, speeding, injury_severity) |> 
  summarise(
    crashes = n()
  ) |> 
  mutate(
    total = sum(crashes),
    prop = crashes/sum(crashes))


crash_death_plot <- cmrpc_crashes_com_type_speed |>
  filter(speeding == "speeding") |> 
  group_by(YEAR, area_type, injury_severity) |> 
  summarise(crashes = n()) |> 
  mutate(
    total = sum(crashes),
    prop = crashes/sum(crashes)) |> 
  ungroup() |> 
  filter(injury_severity == "Fatal & Serious Injury") |> 
  ggplot(aes(x = YEAR, y = prop, color = area_type)) +
  geom_line() +
  geom_smooth(method = "lm", se = FALSE, linewidth = .5, linetype = "dashed") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1.0),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_x_continuous(breaks = seq(2006, 2025, by = 2)) +
  scale_colour_paletteer_d("nationalparkcolors::Acadia") +
  labs(
    title    = "Figure 2: Speeding-Related Severe Injury or Death Crash Rates by Community Type",
    subtitle = "Proportion of speed-related crashes resulting in severe injury or death, 2006–2025",
    x        = NULL,
    y        = "",
    color    = "",
    caption  = "Source: MassDOT crash data\nNote: Rural and Not Rural based on 2019 MA Rrural Policy plan"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(color = "grey20", size = 11),
    plot.caption     = element_text(color = "grey60", size = 9, hjust = 0),
    plot.caption.position = "plot",
    legend.position  = "bottom",
    legend.title     = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90"),
    axis.text        = element_text(color = "grey20"),
    plot.title.position = "plot"
  )

ggsave("crash_by_year_inj_com_type.png", plot= crash_death_plot, width = 7, height = 3.5, dpi = 300)


  
# ------------------------------------------------------------
# Pairwise proportion test for severe injury crashes — Rural vs. each other type
# ------------------------------------------------------------

cmrpc_severity_summary <- cmrpc_crashes_com_type_speed |>
  filter(speeding == "speeding") |>                          # speeding crashes only
  mutate(serious_fatal = injury_severity == "Fatal & Serious Injury") |>
  group_by(area_type) |>
  summarise(
    serious_fatal = sum(serious_fatal, na.rm = TRUE),
    total         = n(),
    .groups       = "drop"
  )

# Test rural against not rural
cmrpc_rural_sev     <- cmrpc_severity_summary |> filter(area_type == "rural")
cmrpc_not_rural_sev <- cmrpc_severity_summary |> filter(area_type == "not rural")

cmrpc_pairwise_severity <- cmrpc_not_rural_sev |>
  rowwise() |>
  mutate(
    test = list(prop.test(
      x = c(cmrpc_rural_sev$serious_fatal, serious_fatal),
      n = c(cmrpc_rural_sev$total,         total)
    )),
    p_value         = test$p.value,
    rural_prop      = test$estimate[[1]],
    comparison_prop = test$estimate[[2]]
  ) |>
  select(area_type, rural_prop, comparison_prop, p_value) |>
  ungroup() |>
  mutate(
    significant = p_value < 0.05
  )

crash_inj_table <- cmrpc_pairwise_severity |>
  select(area_type, comparison_prop, rural_prop, p_value, significant) |>
  mutate(area_type = if_else(area_type == "not rural", "Not Rural", area_type)) |>
  gt() |>
  tab_header(
    title    = "Serious & Fatal Injury Rates in Speeding Crashes by Community Type",
    subtitle = "Pairwise comparison Non Rural vs Rural Towns"
  ) |>
  cols_label(
    area_type        = "Community Type",
    comparison_prop  = "Serious/Fatal Rate",
    rural_prop       = "Rural Towns Rate",
    p_value          = "p-value",
    significant      = "Significant"
  ) |>
  fmt_percent(
    columns  = c(comparison_prop, rural_prop),
    decimals = 1
  ) |>
  fmt_scientific(
    columns  = p_value
  ) |>
  fmt_tf(
    columns  = significant,
    tf_style = "yes-no"
  ) |>
  tab_spanner(
    label   = "Proportion of Speeding Crashes Involving Serious/Fatal Injury",
    columns = c(comparison_prop, rural_prop)
  ) |>
  tab_footnote(
    footnote = "Analysis restricted to speeding-related crashes only."
  ) |>
  tab_footnote(
    footnote = "Source: MassDOT Crash Data 2006 - 2025"
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style     = cell_text(align = "center"),
    locations = cells_body()
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style     = cell_text(align = "center"),
    locations = list(cells_body(), cells_column_labels(), cells_column_spanners())
  ) |>
  tab_options(
    heading.title.font.size    = px(12),
    heading.subtitle.font.size = px(11),
    table.font.size            = px(11),
    footnotes.font.size        = px(9)
  )

gtsave(crash_inj_table, "z_test_crash_inj_table.png", 
       vwidth = 1950, vheight = 1050)
