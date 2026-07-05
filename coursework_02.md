# Coursework 2
bjj36

<!--- DO NOT DELETE THIS LINE --->

<!--- METADATA ANCHOR: MA22019-CW2-2026 --->

# Data Preparation Notes

<!--- DO NOT DELETE THIS LINE - DATA PREPARATION NOTES ANCHOR --->

``` r
library(tidyverse)
library(lubridate)
library(knitr)
library(sf)
library(spatstat)

theme_set(theme_minimal() + theme(axis.line=element_line(color = "black")))

ward_profiles_raw <- read.csv("data/ward_profiles.csv")
# Standardise rental_share to be a numeric data type
ward_profiles <- ward_profiles_raw |>
  mutate(rental_share = as.numeric(gsub("%", "", rental_share)))

# Match ward names to ward_profiles and categorise incidents
incident_reports <- read.csv("data/incident_reports.csv") |>
  mutate(ward_name = case_match(ward_name,
    "High Orchard" ~ "High-Orchard",
    "Market End"   ~ "Market-End",
    "New Dock"     ~ "New-Dock",
    "South Dene"   ~ "South-Dene",
    .default = ward_name)
    ) |>
  mutate(incident_type = case_when(
    str_detect(description, "damage|glass|fencing|bins|graffiti|vandalism") ~ "Vandalism & Damage",
    str_detect(description, "confrontation|altercation|aggressive|threatening|threat") ~ "Threatening Behaviour",
    str_detect(description, "noise|loud music|crowd|shouting|disturbance|gatherings") ~ "Noise & Disorder",
    str_detect(description, "suspicious|loitering|movement|encounters|uneasy") ~ "Suspicious Activity",
    TRUE ~ "Other"
  ))

# Match ward names to ward_profiles
city_wards <- st_read("data/city_wards.shp", quiet = TRUE) |>
  mutate(ward_name = case_match(ward_name,
    "High Orchard" ~ "High-Orchard",
    "Market End"   ~ "Market-End",
    "New Dock"     ~ "New-Dock",
    "South Dene"   ~ "South-Dene",
    .default = ward_name)
    )

# tranforms incidents into shapefile and converts dates into lubridate objects
incidents_sf <- incident_reports |>
  st_as_sf(coords = c("x", "y"), crs = 27700) |>
  mutate(date = ymd(date))

# finds incidents that are logged in the wrong ward
mismatched_incidents <- incidents_sf |>
  st_join(city_wards, left = TRUE) |>
  filter(ward_name.x != ward_name.y)

# matches incident to ward based on location rather than where it was logged
incidents_joined <- incidents_sf |>
  select(-ward_name) |>
  st_join(city_wards, left = TRUE)

# correlation matrix to help determine units
corr_matrix <- cor(ward_profiles[, c("unemployment_rate", "deprivation_score", "rental_share", "population_density", "transport_access", "lighting_coverage", "distance_police_hub", "listed_building_share")], use = "complete.obs")
```

After inspecting, a few notable issues were flagged. Ward names in the
incident_reports data and the city_wards shapefile were occasionally
missing hyphens (e.g. “Market End” for “Market-End”), and so were
corrected to match ward_profiles. The `rental_share` column in
ward_profiles was initially stored as a character string (e.g. “38.3%”)
and so was converted to a numeric data type. There were also NAs in
`transport_access` (3) and `listed_building_share` (3), but were kept
rather than removed, as substituting placeholder values such as 0 would
not necessarily be representative of the ward. Ward names for incidents
were corrected using joins against the boundary file as they were
occasionally misclassified as being in the wrong ward. Incident
descriptions follow a templated format with 16 distinct base sentences.
These were grouped into four categories - Vandalism & Damage (292),
Threatening Behaviour (295), Noise & Disorder (170), and Suspicious
Activity (230) - using keyword matching on the description field.
Finally, the `date` variable was converted to lubridate objects for
later convenience.

`Unemployment_rate`, `rental_share`, `transport_access`,
`lighting_coverage`, and `listed_building_share` all appear to be
percentages based on their observed ranges. `deprivation_score` is
likely scored out of 100, with higher values indicating worse
conditions, supported by its strong positive correlation with
unemployment_rate ($\rho = 0.99$). `population_density` is most likely
people per km², as 12,975 per hectare would exceed the world’s most
densely populated areas, and `distance_police_hub` is a discrete value
from 0 to 5, suggesting a scored variable where 0 is closest and 5
furthest from a police hub, consistent with its positive correlation
with deprivation_score ($\rho = 0.78$).

# Task 1

<!--- DO NOT DELETE THIS LINE - TASK 1 ANCHOR --->

``` r
# gets number of incidents per ward
incident_counts <- incidents_joined |>
  st_drop_geometry() |>
  count(ward_name)

city_wards_counts <- city_wards |>
  left_join(incident_counts, by = "ward_name") |>
  mutate(n = replace_na(n, 0))

ggplot(city_wards_counts, aes(fill = n)) +
  geom_sf(colour = "white", linewidth = 0.3) +
  scale_fill_distiller(palette = "Reds", trans = "reverse") +
  labs(
    fill = "Incidents", 
    title = "Total incidents by ward"
    )
```

![](coursework_02_files/figure-commonmark/task-1-code-a-1.png)

``` r
# shows few wards make up majority of incidents
concentration_table <- incidents_joined |>
  st_drop_geometry() |>
  count(ward_name, sort = TRUE) |>
  mutate(cumulative_share = cumsum(n) / sum(n))
```

The choropleth map is useful in identifying the specific ward level
incident counts. Notably, the north-east has a higher concentration of
incidents compared to the rest of the city, with Maple Cross having the
highest count with 337 incidents, suggesting a non-homogeneous
distribution of events.

``` r
city_boundary <- st_union(city_wards)

coords <- st_coordinates(incidents_joined)
city_ppp <- ppp(
  x = coords[, 1],
  y = coords[, 2],
  window = as.owin(city_boundary)
)

lambda_hat <- density.ppp(city_ppp, edge = TRUE)

plot(lambda_hat, main = "Kernel-smoothed incident intensity")
plot(as.owin(city_boundary), add = TRUE, border = "white", lwd = 0.5)
```

![](coursework_02_files/figure-commonmark/task-1-code-b-1.png)

``` r
cat("Range of lambda: (", signif(min(lambda_hat), 3), ", ", signif(max(lambda_hat), 3), ")", sep = "")
```

    Range of lambda: (2.83e-07, 7.4e-05)

The kernel-smoothed intensity ranges from $2.83 \cdot 10^{-7}$ to
$7.40 \cdot 10^{-5}$ events per unit area, a $\approx 260$-fold
difference, with intensity concentrated in the north-east. The
distribution is highly concentrated in the north-east, with the four
highest-incident wards accounting for 64% of all incidents, while five
wards - Ashfield, Bracken Vale, Canal Side, Northgate, and Old Quay -
record zero incidents, together providing strong evidence of a
non-homogeneous distribution. However, spatial variation in kernel
intensity could also be because of a dependence between events rather
than a non-uniform distribution of incidents.

# Task 2

<!--- DO NOT DELETE THIS LINE - TASK 2 ANCHOR --->

``` r
# joins city wards with shapefile to do ward-level analysis
city_ward_profiles <- city_wards_counts |>
  left_join(ward_profiles, by = "ward_name") |>
  select(ward_name, "incident_count" = n, unemployment_rate, deprivation_score, 
         rental_share, population_density, transport_access, 
         lighting_coverage, distance_police_hub, 
         listed_building_share, geometry)

# Converts to long form for facet plot
city_ward_profiles_long <- city_ward_profiles |>
  pivot_longer(
    cols = -c(ward_name, incident_count, geometry),
    names_to = "Metric",
    values_to = "Value"
  )

# individual ward metric spatial distributions
city_ward_profiles_long |>
  group_by(Metric) |>
  mutate(Value = (Value - min(Value, na.rm = TRUE)) / 
                 (max(Value, na.rm = TRUE) - min(Value, na.rm = TRUE))) |>
  ungroup() |>
  ggplot(aes(fill = Value)) +
  geom_sf(colour = "white", linewidth = 0.2) +
  scale_fill_distiller(palette = "Reds", trans = "reverse") +
  facet_wrap(~ Metric, nrow = 2) +
  labs(
    title = "Standardised choropleth of Ward Metrics",
    fill = "Value"
  ) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.spacing = unit(1.5, "lines"),
  strip.text = element_text(size = 7)
  )
```

``` r
#plots ward metrics against incident counts as a linearity check
city_ward_profiles_long |>
  ggplot(aes(x = Value, y = incident_count)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~ Metric, scales = "free_x") +
  labs(x = "Value", y = "Incident count")
```

``` r
# gets wards with NA values
wards_with_na <- ward_profiles |>
  filter(if_any(everything(), is.na)) |>
  left_join(count(incidents_sf, ward_name), by = "ward_name") |>
  select(ward_name, n)
```

Comparing the spatial distribution of different metrics to the
distribution of incidents, `deprivation_score`, `unemployment_rate`, and
`distance_police_hub` appear to have the closest matching patterns, all
being prominent in the north and north-east of the city. However, none
of the metrics completely match the spatial pattern of the incident
distribution shown in Task 1 enough to explain the incident distribution
by themselves, so further investigation is required into the potential
causes. The relationship between incident counts and ward-level metrics
are linear, but with Maple Cross as a notable outlier, with the highest
number of incidents, and the highest value for many of the metrics,
particularly those reflecting a socioeconomic influence.

PCA can be applied to see if there is a particular combination of
variables that explain the incident distribution. Six wards will be
excluded from the PCA due to missing values in transport_access or
listed_building_share. All six are low-incident wards (3–19 incidents),
and their exclusion is unlikely to affect the results.

``` r
# filters out wards that contain NAs as PCA won't work
pca_vars <- ward_profiles |>
  select(ward_name, unemployment_rate, deprivation_score, rental_share,
         population_density, transport_access, lighting_coverage,
         distance_police_hub, listed_building_share) |>
  na.omit()
  
pca <- pca_vars |> 
  select(-ward_name) |>
  prcomp(scale = TRUE)

# gets proportion of variance explained by each PC and the cumulative sum of variance up to that point
pca_variance_prop <- summary(pca)$importance |>
  as.data.frame() |>
  t() |>
  as.data.frame() |>
  rownames_to_column("Component") |>
  select(Component, "Proportion of Variance", "Cumulative Proportion")

# PC1 and PC2 loadings
pca$rotation[, 1:2] |>
  as.data.frame() |>
  rownames_to_column("Variable") |>
  mutate(Variable = str_replace_all(Variable, "_", " ") |> str_to_title()) |>
  kable(digits = 3)
```

| Variable              |    PC1 |    PC2 |
|:----------------------|-------:|-------:|
| Unemployment Rate     |  0.499 | -0.048 |
| Deprivation Score     |  0.495 | -0.047 |
| Rental Share          |  0.487 | -0.082 |
| Population Density    |  0.044 |  0.670 |
| Transport Access      |  0.046 |  0.669 |
| Lighting Coverage     | -0.269 |  0.089 |
| Distance Police Hub   |  0.438 |  0.121 |
| Listed Building Share |  0.010 | -0.264 |

``` r
# PCA variance table
pca_variance_prop |>
  kable(digits = 3)
```

| Component | Proportion of Variance | Cumulative Proportion |
|:----------|-----------------------:|----------------------:|
| PC1       |                  0.482 |                 0.482 |
| PC2       |                  0.263 |                 0.746 |
| PC3       |                  0.126 |                 0.872 |
| PC4       |                  0.094 |                 0.966 |
| PC5       |                  0.030 |                 0.996 |
| PC6       |                  0.003 |                 0.998 |
| PC7       |                  0.001 |                 1.000 |
| PC8       |                  0.000 |                 1.000 |

PC1, comprised mostly of `unemployment_rate`, `deprivation_score`,
`rental_share`, and `distance_police_hub`, captures a deprivation
dimension and accounts for 48.2% of the total variance. PC2 loads
primarily on `population_density` and `transport_access`, capturing a
density and connectivity dimension, and accounts for a further 26.3%.
Together, PC1-PC4 account for 96.6% of variance, indicating that most
ward-level variation is explained by a small number of underlying
pressures.

``` r
pca_scores <- pca_vars |>
  select(ward_name) |>
  mutate(PC1 = pca$x[, 1], PC2 = pca$x[, 2])

city_ward_profiles <- city_ward_profiles |>
  left_join(pca_scores, by = "ward_name")

city_ward_profiles |>
  select(ward_name, PC1, PC2, geometry) |>
  pivot_longer(
    cols = c(PC1, PC2),
    names_to = "Component",
    values_to = "Score"
  ) |>
  ggplot(aes(fill = Score)) +
  geom_sf(colour = "white", linewidth = 0.3) +
  scale_fill_distiller(palette = "RdBu") +
  facet_wrap(~ Component) +
  labs(
    title = "PCA Choropleth Plots",
    fill = "Score"
    ) +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )
```

![](coursework_02_files/figure-commonmark/task-2-code-c-1.png)

Spatially, neither PC1 nor PC2 individually shows the incident pattern
identified in Task 1. PC1 is most prominent in the northern wards, while
PC2 scores are highest in the eastern wards. Incident density however,
is strongest in the north-east, where both pressures converge. Maple
Cross, the highest-incident ward, sits at the intersection of where PC1
and PC2 are most dominant, consistent with it being exposed to both
socioeconomic deprivation and high density. This suggests that incident
concentration is best explained not by any single factor but by the
combination of socioeconomic strain and dense urban centres - conditions
that may increase both opportunity and motivation for incidents.

# Task 3

<!--- DO NOT DELETE THIS LINE - TASK 3 ANCHOR --->

``` r
# gets wards with highest incident counts
top_wards <- city_ward_profiles |>
  st_drop_geometry() |>
  slice_max(incident_count, n = 10) |>
  select(ward_name, incident_count)

city_ward_profiles |>
  filter(!is.na(distance_police_hub)) |>
  ggplot(aes(x = deprivation_score, y = distance_police_hub, 
             size = incident_count, label = ward_name)) +
  geom_point(alpha = 0.6) +
  geom_text(size = 2.5, vjust = -0.8, check_overlap = TRUE) +
  scale_size_area() +
  labs(
    x = "Deprivation score", 
    y = "Distance from police hub",
    size = "No. Incidents",
    title = "Incident Count by deprivation and police distance"
  )
```

![](coursework_02_files/figure-commonmark/task-3-code-1.png)

The increased count of incidents in the north-east of the city. Wards
such as Maple Cross, Saffron Lea, and Market-End all have high incident
counts and high levels of deprivation, while being far from existing
police hubs. The concentration of incidents here is unlikely to be
explained by a single cause, but rather the compound effect of
socioeconomic strain and dense urban areas as identified in Task 2. Any
measures implemented should be prioritised in these areas, as they are
clearly the most dire and in need of support.

The `distance_police_hub` variable is a primary factor in PC1, and the
scatter plot above shows a clear positive relationship between hub
distance, and the incident count in a ward. The highest incident wards
sit at a score of 4-5, i.e. being the furthest from existing law
enforcement infrastructure. Establishing a hub nearer the high incident
north-east cluster would reduce response time where incidents are most
concentrated and may act as a deterrent. However, the variable is
recorded as a score rather than a precise distance, which may affect the
validity of this recommendation.

As a long term recommendation, the root causes need to be addressed.
PC1, which accounts for 48.2% of the total variance between wards, is
dominated by `unemployment_rate`, `deprivation_score`, and
`rental_share`. Longer term interventions targeting these factors, such
as housing access and employment in these high-scoring PC1 wards,
particularly Maple Cross and Market-End, are likely to reduce incident
rates more sustainably than increasing policing efforts. This will take
longer to have a clear effect, but the strength of the PC1 dimension
suggests it is the most important underlying factor when explaining the
incident distribution throughout the city.

# References

<!--- DO NOT DELETE THIS LINE - REFERENCES ANCHOR --->

    **Prose Word Count:** 992 words (8 words under the 1000-word limit)
