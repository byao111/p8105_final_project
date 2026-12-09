---
title: "Restaurant Inspection Outcomes Across Cuisine Types"
author: "Bowen Yao (by2421)"
output:
  html_document:
    toc: true
    code_folding: hide
    self_contained: true
    keep_md: true
---



## Methods

We compared inspection scores and recorded grade distributions across cuisine
types using the team's inspection-level dataset. We used the same selection
criteria as the borough analysis: inspections dated 2024–2026, a known NYC
borough, a nonmissing and nonnegative finite score, and one of four inspection
types: Cycle Inspection initial inspections and re-inspections, or Pre-permit
(Operational) initial inspections and re-inspections. Administrative, reopening,
compliance, and other inspection types were excluded. These are potentially
gradable inspection types; full official eligibility cannot be verified because
the cleaned dataset does not retain ACTION.

Each observation represents a restaurant–date–inspection type combination.
Restaurants can contribute multiple inspections. For readable comparisons, we
selected the ten cuisine categories with the most distinct restaurants in the
eligible scored sample, excluding missing cuisine labels. The same ten
categories were used in all three figures. Original cuisine labels were retained.

Lower inspection scores indicate fewer violation points. We summarized scores
using means, medians, and interquartile ranges (IQRs). Grade percentages used all
included inspections within each cuisine as the denominator, retaining A, B, C,
N/P/Z, and missing grades. N indicates not yet graded; P and Z indicate pending
statuses. Grades were not inferred from scores. The heatmap shows mean scores
within each borough–cuisine combination, with the number of inspections shown
in each cell. All comparisons are descriptive.

## Data preparation


``` r
inspection_df = read_csv(
  "data/inspection_final.csv",
  col_types = cols(camis = col_character(), zipcode = col_character())
)

borough_levels = c("Bronx", "Brooklyn", "Manhattan", "Queens", "Staten Island")

inspection_types = c(
  "Cycle Inspection / Initial Inspection",
  "Cycle Inspection / Re-inspection",
  "Pre-permit (Operational) / Initial Inspection",
  "Pre-permit (Operational) / Re-inspection"
)

analysis_df = inspection_df |>
  filter(
    year(inspection_date) %in% 2024:2026,
    boro %in% borough_levels,
    inspection_type %in% inspection_types,
    !is.na(score), is.finite(score), score >= 0
  ) |>
  mutate(
    boro = factor(boro, levels = borough_levels),
    grade_group = case_when(
      grade %in% c("A", "B", "C") ~ grade,
      grade %in% c("N", "P", "Z") ~ "N / P / Z",
      is.na(grade) ~ "Missing",
      TRUE ~ "Other"
    ),
    grade_group = factor(
      grade_group, levels = c("A", "B", "C", "N / P / Z", "Missing", "Other")
    )
  )

analysis_df |>
  summarise(
    inspections = n(),
    restaurants = n_distinct(camis),
    missing_cuisine = sum(is.na(cuisine_description))
  ) |>
  knitr::kable()
```



| inspections| restaurants| missing_cuisine|
|-----------:|-----------:|---------------:|
|       65190|       26666|               0|

``` r
top_cuisines = analysis_df |>
  filter(!is.na(cuisine_description)) |>
  distinct(camis, cuisine_description) |>
  count(cuisine_description, name = "restaurants") |>
  arrange(desc(restaurants), cuisine_description) |>
  slice_head(n = 10)

cuisine_df = analysis_df |>
  semi_join(top_cuisines, by = "cuisine_description")
```

The common scored cohort contains 65,190
inspections from 26,666 restaurants.
There are 0 missing cuisine labels
in this cohort. The ten selected cuisines contain
40,063 inspections from
16,350 restaurants, representing
61.5% of the common cohort's
inspections. Included dates for these cuisines range from
2024-01-02 to 2026-11-22;
2026 is not a complete calendar year in this snapshot.

## Cuisine summary


``` r
cuisine_summary = cuisine_df |>
  group_by(cuisine_description) |>
  summarise(
    inspections = n(),
    restaurants = n_distinct(camis),
    mean_score = mean(score),
    median_score = median(score),
    q1 = quantile(score, 0.25),
    q3 = quantile(score, 0.75),
    grade_a_pct = 100 * mean(grade_group == "A"),
    missing_grade_pct = 100 * mean(is.na(grade)),
    .groups = "drop"
  ) |>
  arrange(median_score, mean_score, cuisine_description)

cuisine_order = cuisine_summary$cuisine_description

cuisine_df = cuisine_df |>
  mutate(cuisine_description = factor(cuisine_description, levels = rev(cuisine_order)))

cuisine_summary |>
  mutate(score_iqr = str_c(median_score, " (", q1, "–", q3, ")")) |>
  select(cuisine_description, inspections, restaurants, mean_score,
         score_iqr, grade_a_pct, missing_grade_pct) |>
  knitr::kable(
    digits = 1,
    col.names = c("Cuisine", "Inspections", "Restaurants", "Mean score",
                  "Median (IQR)", "A (%)", "Missing grade (%)")
  )
```



|Cuisine                  | Inspections| Restaurants| Mean score|Median (IQR) | A (%)| Missing grade (%)|
|:------------------------|-----------:|-----------:|----------:|:------------|-----:|-----------------:|
|Coffee/Tea               |        5519|        2139|       15.4|12 (8–20)    |  67.4|              25.0|
|American                 |       10369|        4540|       16.7|12 (9–22)    |  62.8|              27.5|
|Chicken                  |        1898|         737|       17.2|13 (10–22)   |  59.7|              29.9|
|Pizza                    |        4023|        1586|       18.0|13 (10–24)   |  55.9|              31.7|
|Italian                  |        2081|         987|       18.1|13 (10–24)   |  58.7|              30.7|
|Bakery Products/Desserts |        2717|         913|       18.4|13 (10–25)   |  58.4|              30.9|
|Japanese                 |        2203|        1028|       19.2|13 (11–26)   |  53.7|              32.3|
|Mexican                  |        2581|        1097|       19.2|13 (10–26)   |  55.2|              31.6|
|Chinese                  |        5611|        2229|       21.8|17 (12–28)   |  46.2|              36.8|
|Latin American           |        3061|        1094|       21.9|17 (12–28)   |  45.8|              37.7|

## Inspection scores


``` r
cuisine_df |>
  ggplot(aes(x = score, y = cuisine_description)) +
  geom_boxplot(fill = "#7DA7BB", width = 0.6,
               outlier.alpha = 0.15, outlier.size = 0.7) +
  coord_cartesian(xlim = c(0, 60)) +
  labs(
    x = "Inspection score (lower is better)", y = NULL,
    title = "Inspection score distributions across cuisine types",
    subtitle = "Ten cuisines with the most restaurants; ordered by median, then mean score",
    caption = str_c("View zoomed to 0–60; ", sum(cuisine_df$score > 60),
                    " scores above 60 remain in all calculations.")
  ) +
  theme(panel.grid.major.y = element_blank())
```

![](figures/cuisine/score-boxplot-1.png)<!-- -->

## Recorded grade distributions


``` r
grade_summary = cuisine_df |>
  count(cuisine_description, grade_group) |>
  group_by(cuisine_description) |>
  mutate(proportion = n / sum(n)) |>
  ungroup()

grade_summary |>
  ggplot(aes(x = cuisine_description, y = proportion, fill = grade_group)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.7) +
  geom_text(
    aes(
      label = if_else(proportion >= 0.08,
                      scales::percent(proportion, accuracy = 0.1), ""),
      color = if_else(grade_group == "A", "white", "#172B35"),
      group = grade_group
    ),
    position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.3
  ) +
  scale_color_identity() +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c(
    "A" = "#467D92", "B" = "#D2AE60", "C" = "#B56B67",
    "N / P / Z" = "#A5A0B5", "Missing" = "#D5D5D5", "Other" = "#666666"
  )) +
  labs(
    x = NULL, y = "Share of included inspections", fill = "Recorded grade",
    title = "Recorded grades and grade availability across cuisine types",
    caption = "N = not yet graded; P/Z = pending. Missing grades remain in the denominator."
  ) +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank())
```

![](figures/cuisine/grade-distribution-1.png)<!-- -->

## Borough and cuisine


``` r
borough_cuisine = cuisine_df |>
  group_by(boro, cuisine_description) |>
  summarise(
    inspections = n(),
    mean_score = mean(score),
    .groups = "drop"
  )

borough_cuisine |>
  ggplot(aes(x = boro, y = cuisine_description, fill = mean_score)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(
    aes(label = str_c(sprintf("%.1f", mean_score), "\nn = ", inspections)),
    size = 3.2, color = "#172B35"
  ) +
  scale_fill_gradient(low = "#F0F7FA", high = "#80AFC1") +
  labs(
    x = NULL, y = NULL, fill = "Mean score",
    title = "Mean inspection scores by borough and cuisine",
    subtitle = "Labels show mean score and number of inspections; lower scores are better",
    caption = "Sample sizes differ across cells; these are unadjusted descriptive comparisons."
  ) +
  theme(panel.grid = element_blank())
```

![](figures/cuisine/borough-cuisine-heatmap-1.png)<!-- -->

## Results

Among the ten selected cuisines, Coffee/Tea and American had the lowest median
scores (12), while Chinese and Latin American had the highest (17). The other
six cuisines had median scores of 13. The boxplots show substantial overlap
and long upper tails, so these summaries do not indicate that every inspection
within a cuisine had a similar outcome.

Recorded A grades made up
67.4%
of included Coffee/Tea inspections and
62.8%
of American inspections, compared with
46.2%
for Chinese and
45.8%
for Latin American. Missing grades accounted for
25%–37.7%
of included inspections across these cuisines. The percentages describe recorded
inspection outcomes, not the distribution of currently posted restaurant grades.

The heatmap shows that differences between cuisines are not identical across
boroughs. Coffee/Tea mean scores ranged from 15.0 to 15.9, and American mean
scores ranged from 16.6 to 17.0. Chinese inspections had mean scores of 23.8 in
Manhattan and 23.9 in Queens, compared with 18.0 in the Bronx and 18.1 in Staten
Island. Latin American inspections in Staten Island had the highest cell mean
(24.4), but this cell contained only 26 inspections and should be interpreted
cautiously. These are unadjusted comparisons, and means are sensitive to high scores.

## Limitations

These comparisons describe associations, not effects of cuisine on food safety.
The categories are restaurant-reported labels. Inspection type, timing, borough,
and other restaurant characteristics may differ across cuisines. Restaurants
with more inspections contribute more observations, and poorer outcomes may
lead to more frequent inspections. The heatmap separates boroughs but does not
adjust for these other differences. Small borough–cuisine groups should be
interpreted cautiously.

Grade availability is part of the inspection process: initial inspections with
scores above 13 generally do not receive an A/B/C grade at that inspection.
Missing or pending grades therefore should not be interpreted as poor grades.
The source includes active establishments and can change after adjudication;
it is not a complete historical census. Results for the ten selected cuisines
do not describe all cuisine categories in the dataset.

## Sources

- [Team data cleaning](https://github.com/byao111/p8105_final_project/blob/main/data_cleaning.Rmd).
- [Borough analysis and shared selection criteria](https://github.com/byao111/p8105_final_project/blob/zheming-borough-analysis/borough_analysis.Rmd).
- [DOHMH Restaurant Inspection Results and attached documentation](https://data.cityofnewyork.us/Health/DOHMH-New-York-City-Restaurant-Inspection-Results/43nn-pn8j/about_data).
