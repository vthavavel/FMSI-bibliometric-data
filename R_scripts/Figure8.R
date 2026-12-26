library(dplyr)
library(tidyr)
library(ggplot2)

# Load RData and capture its object names
obj <- load(file.choose())
print(obj)
M <- get(obj[1])

# Most productive authors (full names, ties at 7 kept)
top_authors <- M %>%
  separate_rows(AF, sep = ";") %>%
  mutate(
    AF = trimws(AF),
    AF = gsub(",", "", AF),
    AF = tools::toTitleCase(tolower(AF))
  ) %>%
  filter(AF != "") %>%
  count(AF, sort = TRUE) %>%
  filter(n >= 7) %>%
  arrange(n, desc(AF)) %>%
  mutate(AF = factor(AF, levels = AF))

p <- ggplot(top_authors, aes(x = n, y = AF)) +
  
  geom_segment(
    aes(x = 0, xend = n, y = AF, yend = AF),
    color = "gray50",
    linewidth = 0.8
  ) +
  
  geom_point(
    aes(size = n, color = n),
    alpha = 0.9
  ) +
  
  geom_text(
    aes(label = n),
    color = "white",
    size = 3.8,
    fontface = "bold"
  ) +
  
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  scale_size(range = c(6, 12)) +
  
  scale_x_continuous(
    limits = c(0, max(top_authors$n) * 1.15),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_discrete(expand = expansion(add = 1.1)) +
  
  labs(x = "Number of Documents", y = "Authors") +
  
  theme_classic(base_size = 16) +
  theme(
    legend.position = "none",
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 11),
    axis.ticks.y = element_blank(),
    axis.line = element_line(linewidth = 1)
  )

print(p)

# Save high-resolution file for submission
ggsave("Fig8.png", p, width = 8, height = 6, dpi = 300)