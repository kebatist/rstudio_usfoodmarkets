#Katharine Batista Poster Project Code 

# Information Visualization IST 414
# May 2026

# step 0: load packages 
library(tidyverse)
library(ggplot2)
library(dplyr)
library(readr)
library(scales)
library(ggrepel)
library(paletteer)
library(forcats)
library(ggtext)

# 1. Load data

food_value <- read_csv("food_value.csv")
prices     <- read_csv("food_prices.csv")
volume     <- read_csv("food_volume.csv")
value_pct  <- read_csv("food_value_pct.csv")


# 2. Build unified master dataset


value_clean <- food_value %>%
  filter(food_group == "Foods") %>%
  select(year, sub, value_million_dollars)

price_clean <- prices %>%
  filter(food_group == "Import price inflation") %>%
  select(year, sub, inflation = unit_price)

volume_clean <- volume %>%
  filter(food_group == "Foods") %>%
  select(year, sub, volume_tons = volume)

pct_clean <- value_pct %>%
  filter(food_group == "Foods") %>%
  select(year, sub, pct_change)

food_master <- value_clean %>%
  full_join(price_clean, by = c("year", "sub")) %>%
  full_join(volume_clean, by = c("year", "sub")) %>%
  full_join(pct_clean, by = c("year", "sub")) %>%
  arrange(sub, year)


# 3. Add grouped categories


food_master <- food_master %>%
  mutate(
    group = case_when(
      sub %in% c("Beverages", "Coffee, tea, and spices", "Cocoa and chocolate") ~ "Beverages & Stimulants",
      sub %in% c("Fruits", "Vegetables", "Nuts") ~ "Fruits, Vegetables & Nuts",
      sub %in% c("Live meat animals", "Meats", "Dairy", "Fish and shellfish") ~ "Animal Products",
      sub %in% c("Grains", "Sugar and candy") ~ "Grains & Sugar",
      sub %in% c("Vegetable oils") ~ "Oils & Fats",
      TRUE ~ "Other Processed Foods"
    )
  )


# 4. Define final 6‑color palette (from your stacked area chart)


group_palette <- c(
  "Beverages & Stimulants"        = "#DA6B6B",  # green
  "Fruits, Vegetables & Nuts"     = "#E08953",  # orange
  "Animal Products"               = "#F0D480",  # purple
  "Grains & Sugar"                = "#97BBBF",  # pink/magenta
  "Oils & Fats"                   = "#506687",  # lime green
  "Other Processed Foods"         = "#8A7499"   # yellow
)

# 5. Plot 1 — Inflation vs Value Growth (2024)

df_plot1 <- food_master %>%
  filter(year == 2024) %>%
  group_by(group) %>%
  summarise(
    inflation = mean(inflation, na.rm = TRUE),
    pct_change = mean(pct_change, na.rm = TRUE)
  )

ggplot(df_plot1, aes(inflation, pct_change, label = group, fill = group)) +
  geom_point(shape = 21, size = 9, color = "grey20") +
  geom_text_repel(size = 4.5) +
  scale_fill_manual(values = group_palette) +
  labs(
    title = "Import Price Inflation vs Import Value Growth (2024)",
    x = "Price Inflation (%)",
    y = "Import Value Growth (%)"
  ) +
  theme_minimal(base_size = 14)

# 6. Plot 2 — Heatmap with Sunset–Sunrise palette

sunset_pal <- group_palette

df_heat <- food_master %>%
  group_by(group, year) %>%
  summarise(pct_change = mean(pct_change, na.rm = TRUE), .groups = "drop")

ggplot(df_heat, aes(year, group, fill = pct_change)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_gradientn(colours = sunset_pal, name = "YoY % Change") +
  scale_x_continuous(breaks = seq(2000, 2024, 4)) +
  labs(
    title = "U.S. Food Import Value Growth by Major Group",
    subtitle = "Heatmap using Sunset–Sunrise Diverging Palette"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.y = element_text(color = group_palette[df_heat$group]),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

# 7. Plot 3 — Long‑Term Import Value Trends

df_trend <- food_master %>%
  group_by(group, year) %>%
  summarise(value_million_dollars = sum(value_million_dollars, na.rm = TRUE), .groups = "drop")

ggplot(df_trend, aes(year, value_million_dollars, color = group)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = group_palette) +
  scale_y_continuous(labels = label_comma()) +
  scale_x_continuous(breaks = seq(2000, 2024, 4)) +
  labs(
    title = "Trends in U.S. Food Imports by Major Group",
    y = "Million USD", x = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

# 8. Plot 3B — 2024 Snapshot Bar Chart

df_2024 <- food_master %>%
  filter(year == 2024) %>%
  group_by(group) %>%
  summarise(value_million_dollars = sum(value_million_dollars, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(value_million_dollars))

ggplot(df_2024, aes(value_million_dollars, fct_reorder(group, value_million_dollars), fill = group)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = comma(value_million_dollars)), hjust = -0.1, size = 4) +
  scale_fill_manual(values = group_palette) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "U.S. Food Imports by Major Group (2024)",
    x = "Million USD", y = NULL
  ) +
  theme_minimal(base_size = 13)

# 9. Plot 4 — Share of Total Imports Over Time

df_share <- food_master %>%
  group_by(year, group) %>%
  summarise(value = sum(value_million_dollars, na.rm = TRUE), .groups = "drop") %>%
  group_by(year) %>%
  mutate(share = value / sum(value)) %>%
  ungroup()

ggplot(df_share, aes(year, share, fill = group)) +
  geom_area(color = "white", linewidth = 0.3, alpha = 0.9) +
  scale_fill_manual(values = group_palette) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_continuous(breaks = seq(2000, 2024, 4)) +
  labs(
    title = "Share of U.S. Food Imports by Major Group Over Time",
    x = "Year", y = "Share of Total Imports"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom")

# 10. Separate Legend Graphic (color‑coded bullets)

legend_df <- food_master %>%
  select(group, sub) %>%
  distinct() %>%
  arrange(group, sub)

legend_plot <- legend_df %>%
  group_by(group) %>%
  summarise(
    sub_list = paste0(
      "<span style='color:", group_palette[group], "'>•</span> ",
      sub,
      collapse = "<br>"
    ),
    .groups = "drop"
  ) %>%
  ggplot(aes(x = 0, y = 0, label = sub_list)) +
  geom_richtext(
    hjust = 0, vjust = 1,
    size = 4, lineheight = 1.15,
    fill = NA, label.color = NA
  ) +
  facet_wrap(~ group, ncol = 2, scales = "free_y") +
  theme_void(base_size = 14) +
  theme(
    strip.text = element_text(
      size = 14, face = "bold",
      color = group_palette[levels(factor(legend_df$group))],
      hjust = 0
    ),
    plot.margin = margin(20, 20, 20, 20)
  )

legend_plot
