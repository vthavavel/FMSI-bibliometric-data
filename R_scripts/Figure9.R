library(dplyr)
library(ggplot2)

# Create temporary source data (original M unchanged)
top_sources <- M %>%
  mutate(
    SO = case_when(
      grepl("TRANSACTIONS ON GEOSCIENCE AND REMOTE SENSING",
            SO, ignore.case = TRUE) ~ "IEEE TGRS",
      
      grepl("JOURNAL OF SELECTED TOPICS IN APPLIED EARTH",
            SO, ignore.case = TRUE) ~ "IEEE JSTARS",
      
      toupper(trimws(SO)) == "REMOTE SENSING" ~ "Remote Sens.",
      
      grepl("TRANSACTIONS ON PATTERN ANALYSIS AND MACHINE",
            SO, ignore.case = TRUE) ~ "IEEE TPAMI",
      
      grepl("INTERNATIONAL GEOSCIENCE AND REMOTE SENSING SYMPOSIUM",
            SO, ignore.case = TRUE) ~ "IEEE IGARSS",
      
      grepl("ROBOTICS AND AUTOMATION LETTERS",
            SO, ignore.case = TRUE) ~ "IEEE RA-L",
      
      grepl("ISPRS JOURNAL OF PHOTOGRAMMETRY",
            SO, ignore.case = TRUE) ~ "ISPRS JPRS",
      
      grepl("GEOSCIENCE AND REMOTE SENSING MAGAZINE",
            SO, ignore.case = TRUE) ~ "IEEE GRSM",
      
      grepl("GEOSCIENCE AND REMOTE SENSING LETTERS",
            SO, ignore.case = TRUE) ~ "IEEE GRSL",
      
      grepl("CONFERENCE ON COMPUTER VISION AND PATTERN RECOGNITION",
            SO, ignore.case = TRUE) ~ "CVPR",
      grepl("INTERNATIONAL JOURNAL OF APPLIED EARTH OBSERVATION AND GEOINFORMATION",
            SO, ignore.case = TRUE) ~ "IJAEOG",
      
      TRUE ~ SO
    )
  ) %>%
  filter(!is.na(SO), SO != "") %>%
  count(SO, sort = TRUE) %>%
  slice_head(n = 10)

# Plot
p <- ggplot(
  top_sources,
  aes(x = n, y = reorder(SO, n))
) +
  geom_segment(
    aes(x = 0, xend = n,
        yend = reorder(SO, n)),
    color = "gray50",
    linewidth = 0.8
  ) +
  geom_point(
    aes(size = n, color = n),
    alpha = 0.95
  ) +
  geom_text(
    aes(label = n),
    color = "white",
    size = 4,
    fontface = "bold"
  ) +
  scale_color_gradient(
    low = "skyblue",
    high = "darkblue"
  ) +
  scale_size_continuous(
    range = c(9, 15),
    guide = "none"
  ) +
scale_x_continuous(
    limits = c(0, max(top_sources$n) * 1.15),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_discrete(
    expand = expansion(add = 0.9)
  ) +
  labs(
    x = "Number of Documents",
    y = "Publication Sources"
  ) +
  theme_classic(base_size = 16) +
  theme(
    legend.position = "none",
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 11),
    axis.ticks.y = element_blank()
  )

print(p)

# Save figure
ggsave(
  "Most_Productive_Sources.png",
  p,
  width = 9,
  height = 5,
  dpi = 600,
  bg = "white"
)