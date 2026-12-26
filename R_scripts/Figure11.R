library(dplyr); library(ggplot2)

# ---- Shared abbreviation function (use for BOTH figures) ----
abbr_source <- function(SO) {
  case_when(
    grepl("TRANSACTIONS ON GEOSCIENCE AND REMOTE SENSING", SO, ignore.case = TRUE) ~ "IEEE TGRS",
    grepl("JOURNAL OF SELECTED TOPICS IN APPLIED EARTH", SO, ignore.case = TRUE)   ~ "IEEE JSTARS",
    toupper(trimws(SO)) == "REMOTE SENSING"                                        ~ "Remote Sens.",
    grepl("TRANSACTIONS ON PATTERN ANALYSIS AND MACHINE", SO, ignore.case = TRUE)   ~ "IEEE TPAMI",
    grepl("INTERNATIONAL GEOSCIENCE AND REMOTE SENSING SYMPOSIUM", SO, ignore.case = TRUE) ~ "IEEE IGARSS",
    grepl("ROBOTICS AND AUTOMATION LETTERS", SO, ignore.case = TRUE)               ~ "IEEE RA-L",
    grepl("ISPRS JOURNAL OF PHOTOGRAMMETRY", SO, ignore.case = TRUE)               ~ "ISPRS JPRS",
    grepl("GEOSCIENCE AND REMOTE SENSING MAGAZINE", SO, ignore.case = TRUE)        ~ "IEEE GRSM",
    grepl("GEOSCIENCE AND REMOTE SENSING LETTERS", SO, ignore.case = TRUE)         ~ "IEEE GRSL",
    grepl("COMPUTER VISION AND PATTERN RECOGNITION WORKSHOP", SO, ignore.case = TRUE) ~ "CVPRW",
    grepl("CONFERENCE ON COMPUTER VISION AND PATTERN RECOGNITION", SO, ignore.case = TRUE) ~ "CVPR",
    grepl("WINTER CONFERENCE ON APPLICATIONS OF COMPUTER VISION WORKSHOP", SO, ignore.case = TRUE) ~ "WACVW",
    grepl("WINTER CONFERENCE ON APPLICATIONS OF COMPUTER VISION", SO, ignore.case = TRUE) ~ "WACV",
    grepl("INTERNATIONAL CONFERENCE ON COMPUTER VISION", SO, ignore.case = TRUE)   ~ "ICCV",
    grepl("ECCV|EUROPEAN CONFERENCE ON COMPUTER VISION", SO, ignore.case = TRUE)   ~ "ECCV",
    grepl("NEURAL INFORMATION PROCESSING SYSTEMS", SO, ignore.case = TRUE)         ~ "NeurIPS",
    grepl("INTERNATIONAL JOURNAL OF APPLIED EARTH OBSERVATION", SO, ignore.case = TRUE) ~ "IJAEOG",
    grepl("INTERNATIONAL JOURNAL OF GEOGRAPHICAL INFORMATION SCIENCE", SO, ignore.case = TRUE) ~ "IJGIS",
    grepl("ACM TRANSACTIONS ON SPATIAL ALGORITHMS", SO, ignore.case = TRUE)        ~ "ACM TSAS",
    TRUE ~ SO
  )
}

# ---- Most cited sources ----
source_citations <- M %>%
  filter(!is.na(SO), SO != "") %>%
  mutate(SO = abbr_source(SO)) %>%
  group_by(SO) %>%
  summarise(Total_Citations = sum(as.numeric(TC), na.rm = TRUE), Articles = n()) %>%
  arrange(desc(Total_Citations)) %>%
  slice_head(n = 10)

p <- ggplot(source_citations, aes(x = Total_Citations, y = reorder(SO, Total_Citations))) +
  geom_segment(aes(x = 0, xend = Total_Citations, yend = reorder(SO, Total_Citations)),
               color = "gray50", linewidth = 0.8) +
  geom_point(aes(color = Total_Citations), size = 11, alpha = 0.95) +
  geom_text(aes(label = Total_Citations), color = "white", size = 3.5, fontface = "bold") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  scale_size_continuous(range = c(10, 16), guide = "none") +
  scale_x_continuous(limits = c(0, max(source_citations$Total_Citations) * 1.15),
                     expand = expansion(mult = c(0, 0))) +
  scale_y_discrete(expand = expansion(add = 0.9)) +
  coord_cartesian(clip = "off") +
  labs(x = "Total Citations", y = "Publication Sources") +
  theme_classic(base_size = 16) +
  theme(legend.position = "none",
        axis.title = element_text(face = "bold", size = 13),
        axis.text  = element_text(size = 11),
        axis.ticks.y = element_blank(),
        plot.margin = margin(10, 25, 10, 10))

print(p)
ggsave("Most_Cited_Sources.png", p, width = 9, height = 5, dpi = 600, bg = "white")