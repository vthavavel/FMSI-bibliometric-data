library(dplyr)
library(tidyr)
library(ggplot2)
M2 <- metaTagExtraction(M, Field = "AU_CO", sep = ";")
country_data <- M2 %>%
  mutate(
    countries = strsplit(AU_CO, ";")
  ) %>%
  rowwise() %>%
  mutate(
    countries = list(unique(trimws(unlist(countries)))),
    country_count = length(countries),
    Collaboration = ifelse(country_count == 1, "SCP", "MCP")
  ) %>%
  unnest(countries) %>%
  ungroup() %>%
  filter(countries != "")

CP <- country_data %>%
  count(countries, Collaboration) %>%
  pivot_wider(
    names_from = Collaboration,
    values_from = n,
    values_fill = 0
  ) %>%
  mutate(
    Total = SCP + MCP
  ) %>%
  arrange(desc(Total)) %>%
  slice_head(n = 10)

CP_long <- CP %>%
  pivot_longer(
    cols = c(SCP, MCP),
    names_to = "Collaboration",
    values_to = "Documents"
  )

p <- ggplot(
  CP_long,
  aes(
    x = reorder(countries, Total),
    y = Documents,
    fill = Collaboration
  )
) +
  geom_col(width = 0.9) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "SCP" = "#00BFC4",
      "MCP" = "#F8766D"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = "Countries",
    y = "Number of Documents",
    fill = "Collaboration",
    caption = "SCP: Single Country Publications, MCP: Multiple Country Publications"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 11),
    legend.title = element_text(face = "bold",size=11),
    legend.position = c(0.75, 0.35),
    legend.text = element_text(
      size = 10),
    legend.background = element_rect(
      fill = "white",
      colour = "black"
    )
  )

print(p)

