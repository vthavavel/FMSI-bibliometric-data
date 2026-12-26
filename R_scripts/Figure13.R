library(bibliometrix)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# Extract author countries
M <- metaTagExtraction(M, Field = "AU_CO", sep = ";")

country_citations <- M %>%
  mutate(
    DocID = row_number(),
    TC = as.numeric(TC)
  ) %>%
  separate_rows(AU_CO, sep = ";") %>%
  mutate(AU_CO = trimws(AU_CO)) %>%
  filter(!is.na(AU_CO), AU_CO != "") %>%
  
  # Count each publication only once per country
  distinct(DocID, AU_CO, .keep_all = TRUE) %>%
  
  group_by(AU_CO) %>%
  summarise(
    Publications = n(),
    Total_Citations = sum(TC, na.rm = TRUE),
    Citations_per_Publication = round(Total_Citations / Publications, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Citations)) %>%
  slice_head(n = 10) %>%
  mutate(
    AU_CO = tools::toTitleCase(tolower(AU_CO)),
    AU_CO = ifelse(AU_CO == "Usa", "USA", AU_CO)
  )

print(country_citations, width = Inf)

p <- ggplot(
  country_citations,
  aes(x = Total_Citations, y = reorder(AU_CO, Total_Citations))
) +
  
  geom_segment(
    aes(x = 0, xend = Total_Citations,
        y = reorder(AU_CO, Total_Citations),
        yend = reorder(AU_CO, Total_Citations)),
    color = "gray50",
    linewidth = 0.8
  ) +
  
  geom_point(
    aes(size = log10(Total_Citations), color = Total_Citations),
    alpha = 0.9
  ) +
  
  geom_text(
    aes(label = comma(round(Total_Citations))),
    hjust = -0.25,
    color = "black",
    size = 4,
    fontface = "bold"
  ) +
  
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  scale_size(range = c(2, 5)) +
  
  scale_x_continuous(
    limits = c(0, max(country_citations$Total_Citations) * 1.35),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_discrete(expand = expansion(add = 1)) +
  
  labs(x = "Total Citations", y = "Countries") +
  
  theme_classic(base_size = 16) +
  theme(
    legend.position = "none",
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank(),
    axis.ticks.y = element_blank()
  )

print(p)

ggsave("Fig13.png", p, width = 8, height = 6, dpi = 300)