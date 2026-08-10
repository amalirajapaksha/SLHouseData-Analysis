library(SLpopData)
library(dplyr)
library(tidyr)
library(ggplot2)


# load data
data("DIShouse_by_Floor")
head(DIShouse_by_Floor)

# Create country-level data
country_floor <- DIShouse_by_Floor|>
  group_by(Year) |>
  summarise(
    across(
      where(is.double),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  ) |>
  pivot_longer(
    cols = c(Cement,`Terrazzo/Tile/Granite/Wood(finished)/Titanium`, Concrete, Mud, Wood, Sand, Other, Not_Relavent),
    names_to = "Floor_Type",
    values_to = "No_of_Houseing_Units"
  ) |>
  mutate(
    Percentage = (No_of_Houseing_Units / Total_Housing_Units) * 100,
    Year = factor(Year)
  )

 
# Plot - Population Counts
p_count <- ggplot(
  country_floor,
  aes(
    x = Floor_Type,
    y = No_of_Houseing_Units,
    fill = Year
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.7
  ) +
  geom_text(
    aes(label = scales::comma(No_of_Houseing_Units)),
    position = position_dodge(width = 0.75),
    vjust = -0.3,
    size = 4
  ) +
  labs(
    title = "Age Structure Comparison of Sri Lanka: 2012 vs 2024",
    x = "Age Group",
    y = "Population Count",
    fill = "Year"
  ) +
  scale_fill_manual(
    values = c(
      "2012" = "#fc8d62",
      "2024" = "#66c2a5"
    )
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

p_count





# Plot
p <- ggplot(
  country_floor,
  aes(
    x = Floor_Type,
    y = Percentage,
    fill = Year
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.3f%%", Percentage)),
    position = position_dodge(width = 0.8),
    vjust = -0.3,
    size = 4
  ) +
  labs(
    title = "Age Structure Comparison of Sri Lanka: 2012 vs 2024",
    x = "Age Group",
    y = "Population Percentage (%)",
    fill = "Year"
  ) +
  scale_fill_manual(
    values = c(
      "2012" = "#fc8d62",
      "2024" = "#66c2a5"
    )
  ) +
  expand_limits(y = max(country_floor$Percentage) * 1.1) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5
    )
  )

p   





library(treemapify)
library(ggplot2)

ggplot(
  country_floor,
  aes(
    area = No_of_Houseing_Units,
    fill = Floor_Type,
    label = paste0(
      Floor_Type,
      "\n",
      round(Percentage, 1), "%"
    )
  )
) +
  geom_treemap() +
  geom_treemap_text(
    colour = "white",
    place = "centre",
    grow = TRUE,
    reflow = TRUE
  ) +
  facet_wrap(~ Year) +
  labs(
    title = "Floor Materials of Housing Units in Sri Lanka",
    subtitle = "Comparison of 2012 and 2024 Census Data",
    fill = "Floor Material"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )



library(dplyr)
library(plotly)

# 2012
floor_2012 <- country_floor |>
  filter(Year == 2012) |>
  mutate(parents = "")

p2012 <- plot_ly(
  data = floor_2012,
  type = "treemap",
  labels = ~Floor_Type,
  values = ~No_of_Houseing_Units,
  parents = ~parents,
  textinfo = "label+value+percent parent"
) |>
  layout(
    title = "2012"
  )


# 2024
floor_2024 <- country_floor |>
  filter(Year == 2024) |>
  mutate(parents = "")

p2024 <- plot_ly(
  data = floor_2024,
  type = "treemap",
  labels = ~Floor_Type,
  values = ~No_of_Houseing_Units,
  parents = ~parents,
  textinfo = "label+value+percent parent"
) |>
  layout(
    title = "2024"
  )



