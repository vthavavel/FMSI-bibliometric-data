library(dplyr)
library(ggplot2)

library(bibliometrix)

# 1. Load RData file
load(file.choose())
getwd()

annual_prod <- M %>%
  count(PY) %>%
  arrange(PY)

p <- ggplot(annual_prod,
            aes(x = PY, y = n)) +
  geom_area(fill = "skyblue", alpha = 0.35) +
  geom_line(color = "darkblue", linewidth = 1.3) +
  geom_point(color = "red", size = 3) +
  geom_text(aes(label = n),
            vjust = -0.8,
            size = 4,
            fontface = "bold") +
  scale_x_continuous(breaks = annual_prod$PY) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    x = "Year",
    y = "Articles"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(face = "bold", size = 13),
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 11),
    axis.text.y = element_text(size = 11),
    axis.line = element_line(linewidth = 1)
  )

print(p)

