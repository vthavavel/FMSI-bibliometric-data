library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(scales)

# Top 10 documents by total citations
top_docs <- M %>%
  mutate(
    TC = as.numeric(TC),
    PY = as.numeric(PY),
    FirstAuthor = str_extract(AU, "^[^;]+"),
    Label = paste0(FirstAuthor, ", ", PY),
    CPY = TC / (2026 - PY + 1)
  ) %>%
  arrange(desc(TC)) %>%
  slice_head(n = 10) %>%
  mutate(
    Label = factor(Label, levels = rev(unique(Label)))
  )

# Prepare data for two panels
plot_data <- top_docs %>%
  select(Label, TC, CPY) %>%
  pivot_longer(
    cols = c(TC, CPY),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  mutate(
    Metric = factor(
      Metric,
      levels = c("TC", "CPY"),
      labels = c("Total Citations", "Citations per Year")
    ),
    Value_Label = ifelse(
      Metric == "Total Citations",
      sprintf("%.0f", Value),
      sprintf("%.1f", Value)
    )
  ) %>%
  group_by(Metric) %>%
  mutate(
    Circle_Size = rescale(Value, to = c(9, 18)),
    Color_Value = rescale(Value, to = c(0, 1))
  ) %>%
  ungroup()

# Independent color palettes for each panel
left_colors <- colorRampPalette(
  c("#243B53", "#62B5F6")
)(100)

right_colors <- colorRampPalette(
  c("#243B53", "#304D6D")
)(100)

plot_data <- plot_data %>%
  mutate(
    Point_Color = ifelse(
      Metric == "Total Citations",
      left_colors[pmax(1, round(Color_Value * 99) + 1)],
      right_colors[pmax(1, round(Color_Value * 99) + 1)]
    )
  )

# Independent x-axis limits with extra room so circles are not cut
panel_limits <- plot_data %>%
  group_by(Metric) %>%
  summarise(
    Value = max(Value) * 1.30,
    .groups = "drop"
  )

# Plot
p <- ggplot(plot_data, aes(x = Value, y = Label)) +
  
  # give each facet its own maximum x-range
  geom_blank(
    data = panel_limits,
    aes(x = Value, y = NULL),
    inherit.aes = FALSE
  ) +
  
  # horizontal guide lines
  geom_segment(
    aes(x = 0, xend = Value, yend = Label),
    color = "gray55",
    linewidth = 0.7
  ) +
  
  # vertical axis line in BOTH panels
  geom_vline(
    xintercept = 0,
    color = "black",
    linewidth = 0.8
  ) +
  
  # circles
  geom_point(
    aes(size = Circle_Size, fill = Point_Color),
    shape = 21,
    color = "white",
    stroke = 0.2,
    alpha = 0.95
  ) +
  
  # labels inside circles
  geom_text(
    aes(label = Value_Label),
    color = "white",
    size = 3.2,
    fontface = "bold"
  ) +
  
  facet_wrap(
    ~Metric,
    nrow = 1,
    scales = "free_x"
  ) +
  
  scale_size_identity() +
  scale_fill_identity() +
  
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  scale_y_discrete(
    expand = expansion(add = 1)
  ) +
  
  coord_cartesian(clip = "off") +
  
  labs(
    x = "Citation Impact",
    y = "Documents"
  ) +
  
  theme_classic(base_size = 13) +
  theme(
    strip.background = element_rect(
      fill = "white",
      color = "black",
      linewidth = 0.6
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    axis.title = element_text(
      face = "bold",
      size = 12
    ),
    axis.text = element_text(size = 10),
    axis.ticks.y = element_blank(),
    panel.spacing = grid::unit(0.4, "cm"),
    plot.margin = margin(10, 20, 10, 10)
  )

print(p)

ggsave(
  "Top10_Citations_CPY.png",
  plot = p,
  width = 11,
  height = 5.5,
  dpi = 300
)