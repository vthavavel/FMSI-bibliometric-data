library(ggplot2)

kw <- data.frame(
  keyword = c("foundation models", "remote sensing", "vision foundation models",
              "deep learning", "semantic segmentation", "transformers",
              "large language models", "self-supervised learning",
              "object detection", "computer vision"),
  occurrences = c(199, 147, 67, 50, 47, 36, 27, 26, 22, 16)
)

kw$keyword <- factor(kw$keyword, levels = rev(kw$keyword))   # highest at top

p <- ggplot(kw, aes(x = occurrences, y = keyword)) +
  geom_segment(aes(x = 0, xend = occurrences, yend = keyword),
               linewidth = 1, colour = "grey30") +
  geom_point(aes(size = occurrences, colour = occurrences), alpha = 0.9) +
  geom_text(aes(label = occurrences), colour = "white",
            fontface = "bold", size = 4) +
  scale_size(range = c(9, 19), guide = "none") +
  scale_colour_gradient(low = "#74B9E6", high = "#14136E", guide = "none") +
  scale_x_continuous(trans = "sqrt",
                     breaks = c(0, 10, 25, 50, 100, 150, 200),
                     limits = c(0, 260), expand = c(0, 0)) +
  scale_y_discrete(expand = expansion(add = 0.7)) +
  coord_cartesian(clip = "off") +
  labs(x = "Keyword Occurrences", y = "Keywords") +
  theme_classic(base_size = 14) +
  theme(axis.title  = element_text(face = "bold"),
        axis.text.y = element_text(colour = "black"),
        axis.line   = element_line(linewidth = 0.8),
        plot.margin = margin(10, 40, 10, 10))

print(p)
ggsave("Top10_Keywords.png", p, width = 10, height = 5.5, dpi = 600)