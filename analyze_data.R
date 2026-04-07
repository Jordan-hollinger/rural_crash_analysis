library(tidyverse)
library(arrow)
library(janitor)
library(gt)

# ------------------------------------------------------------
# Load data
# ------------------------------------------------------------

crashes_all <- read_parquet("data/crashes_2006_2025.parquet")
ma_community_types <- read_parquet("data/ma_community_types.parquet")

crashes_all_com_type <-  crashes_all |>
  mutate(
    CITY_TOWN_NAME_join = str_to_title(CITY_TOWN_NAME),
    CITY_TOWN_NAME_join = if_else(CITY_TOWN_NAME_join == "Gay Head/Aquinnah", "Aquinnah", CITY_TOWN_NAME_join)) |> 
  left_join(ma_community_types, join_by(CITY_TOWN_NAME_join == municipality))

rm(crashes_all, ma_community_types)
gc()

crashes_all_com_type |> count(community_subtype, DRVR_CNTRB_CIRC_CL)

# ------------------------------------------------------------
# Explore contributing factor vars
# ------------------------------------------------------------
crashes_all |> 
  filter(str_detect(DRVR_CNTRB_CIRC_CL, "Exceeded authorized speed limit")) |> 
  distinct(DRVR_CNTRB_CIRC_CL)

miss_drv_cntrb <- crashes_all_com_type |> filter(is.na(DRVR_CNTRB_CIRC_CL))

miss_drv_cntrb |> group_by(community_type) |> 
  summarize(crashes = n())

#two potential values to consider
#main: Exceeded authorized speed limit
#secondary: Driving too fast for conditions

# ------------------------------------------------------------
# Code speeding/no speeding present based on Exceeded authorized speed limit
# ------------------------------------------------------------

#note, N/A Values dropped

crashes_all_com_type_speed <- crashes_all_com_type |> 
  filter(!is.na(DRVR_CNTRB_CIRC_CL)) |> 
  mutate(speeding = case_when(
    str_detect(DRVR_CNTRB_CIRC_CL, "Exceeded authorized speed limit") ~ "speeding",
    .default = "no speeding"
  )) |> 
  select(CITY_TOWN_NAME_join, community_type, community_subtype, speeding, F_F_CLASS, DRVR_CNTRB_CIRC_CL, YEAR, RPA_ABBR)

# ------------------------------------------------------------
# Group by community type
# ------------------------------------------------------------

crashes_all_com_type_speed |> 
  group_by(community_type, speeding) |>
  summarise(
    crashes = n()
  ) |> 
  mutate(
    prop = crashes/sum(crashes)
  )


crashes_all_com_type_speed |> 
  #filter(YEAR >= 2020) |> 
  group_by(community_type, speeding) |>
  summarise(
    crashes = n()
  ) |> 
  mutate(
    prop = crashes/sum(crashes)
  )

crashes_all_com_type_speed |> #filter(YEAR >= 2020) |> 
ggplot(aes(x = community_type, fill = speeding))+
  geom_bar(position="fill")

# ------------------------------------------------------------
# Chi-square test with all data
# ------------------------------------------------------------

# Build the contingency table from your summary data
contingency_table <- crashes_all_com_type_speed |>
  group_by(community_type, speeding) |>
  summarise(crashes = n(), .groups = "drop") |>
  pivot_wider(names_from = speeding, values_from = crashes) |>
  column_to_rownames("community_type") |>
  as.matrix()

contingency_table

chisq.test(contingency_table)

# ------------------------------------------------------------
# Pairwise proportion test — Rural vs. each other type
# ------------------------------------------------------------

summary_data <- crashes_all_com_type_speed |>
  group_by(community_type, speeding) |>
  summarise(crashes = n(), .groups = "drop") |>
  pivot_wider(names_from = speeding, values_from = crashes) |>
  clean_names() |> 
  group_by(community_type) |> 
  mutate(total = sum(no_speeding, speeding))


# Test Rural Towns against each other type
rural <- summary_data |> filter(community_type == "Rural Towns")
others <- summary_data |> filter(community_type != "Rural Towns")
inner_core <- summary_data |> filter(community_type == "Inner Core")
reg_urb <- summary_data |> filter(community_type == "Regional Urban Centers")

#Manual examples with one comparison
rur_inner <- prop.test(x = c(rural$speeding, inner_core$speeding),
          n = c(rural$total, inner_core$total))

rur_reg_urb <- prop.test(x = c(rural$speeding, reg_urb$speeding),
          n = c(rural$total, reg_urb$total))

#rural against all others
pairwise_tests <- others |>
  rowwise() |>
  mutate(
    test = list(prop.test(
      x = c(rural$speeding, speeding),
      n = c(rural$total,    total)
    )),
    p_value  = test$p.value,
    rural_prop    = test$estimate[[1]],
    comparison_prop = test$estimate[[2]]
  ) |>
  select(community_type, rural_prop, comparison_prop, p_value) |>
  ungroup()

pairwise_tests

pairwise_tests <- pairwise_tests |>
  mutate(
    p_adjusted = p.adjust(p_value, method = "bonferroni"),
    significant = p_adjusted < 0.05
  )

pairwise_tests |>
  select(community_type, comparison_prop, rural_prop, p_adjusted, significant) |>
  gt() |>
  tab_header(
    title    = "Speeding-Related Crash Rates by Community Type",
    subtitle = "Pairwise comparison against Rural Towns"
  ) |>
  cols_label(
    community_type   = "Community Type",
    comparison_prop  = "Speeding Rate",
    rural_prop       = "Rural Towns Rate",
    p_adjusted       = "Adjusted p-value",
    significant      = "Significant"
  ) |>
  fmt_percent(
    columns  = c(comparison_prop, rural_prop),
    decimals = 1
  ) |>
  fmt_scientific(
    columns  = p_adjusted
  ) |>
  fmt_tf(
    columns  = significant,
    tf_style = "yes-no"
  ) |>
  tab_spanner(
    label   = "Proportion of Crashes Involving Speeding",
    columns = c(comparison_prop, rural_prop)
  ) |>
  tab_footnote(
    footnote = "P-values adjusted using Bonferroni correction for multiple comparisons."
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  )



# ------------------------------------------------------------
# Pairwise proportion test — CMRPC Region Scheme
# ------------------------------------------------------------

crashes_all_com_type_speed |> filter(RPA_ABBR == "CMRPC") |> 
  group_by(community_type, speeding) |> 
  summarize(
    crashes = n()
  ) |> 
  mutate(prop = crashes/sum(crashes))

crashes_all_com_type_speed |> filter(is.na(DRVR_CNTRB_CIRC_CL))



