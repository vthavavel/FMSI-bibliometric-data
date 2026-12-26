# install.packages(c("bibliometrix", "ggplot2"))   # first time only
library(bibliometrix); library(ggplot2)

# ===== 1. Data and keyword files =====
load(file.choose())                                   # WoS_OA_merged.RData -> M
stop <- trimws(readLines(file.choose()))              # stopwords.txt
stop <- unique(c(stop[stop != ""], "sensors", "training-free"))
syn  <- trimws(readLines(file.choose()))              # synonyms.txt
syn  <- syn[syn != ""]
syn[grepl("^vision foundation models;", syn)] <- paste0(syn[grepl("^vision foundation models;", syn)], ";visual foundation models;visual foundation model")
syn[grepl("^pre-training;", syn)] <- paste0(syn[grepl("^pre-training;", syn)], ";pretrained model;pre-trained model")

# ===== 2. Thematic evolution =====
nexus <- thematicEvolution(M, field = "DE", years = c(2023, 2025),
                           n = 250, minFreq = 7, ngrams = 1,
                           remove.terms = stop, synonyms = syn)
periods <- c("2019–2023", "2024–2025", "2025-2026")

# ===== 3. Build the Sankey layout =====
nd  <- nexus$Nodes; ed <- nexus$Edges
val <- intersect(c("Inc_Weighted", "Inclusion", "weight"), names(ed))[1]
off <- ifelse(min(c(ed$from, ed$to)) == 0, 1, 0)       # node ids may start at 0
nd$idx <- seq_len(nrow(nd))
nd$col <- as.integer(factor(nd$slice))
E <- data.frame(s = ed$from + off, t = ed$to + off, v = ed[[val]])
E <- E[E$v > 0, ]

out_v <- tapply(E$v, E$s, sum); in_v <- tapply(E$v, E$t, sum)
nd$h <- pmax(out_v[as.character(nd$idx)], in_v[as.character(nd$idx)], na.rm = TRUE)
nd$h[is.na(nd$h)] <- min(E$v)

gap <- 0.06 * max(tapply(nd$h, nd$col, sum))
H   <- max(sapply(split(nd$h, nd$col), function(h) sum(h) + gap * (length(h) - 1)))
nd$ymax <- nd$ymin <- NA
for (c in unique(nd$col)) {
  r <- which(nd$col == c); tot <- sum(nd$h[r]) + gap * (length(r) - 1)
  top <- H - (H - tot) / 2
  for (j in r) { nd$ymax[j] <- top; nd$ymin[j] <- top - nd$h[j]; top <- nd$ymin[j] - gap }
}
ymax_of <- function(i) nd$ymax[match(i, nd$idx)]

E <- E[order(E$s, -ymax_of(E$t)), ]
E$s_top <- ymax_of(E$s) - ave(E$v, E$s, FUN = function(x) c(0, head(cumsum(x), -1)))
E <- E[order(E$t, -ymax_of(E$s)), ]
E$t_top <- ymax_of(E$t) - ave(E$v, E$t, FUN = function(x) c(0, head(cumsum(x), -1)))

# colours: same theme name = same colour; flows between different themes in grey
pal <- setNames(hcl.colors(length(unique(nd$name)), "Set 2"), unique(nd$name))
nd$fill <- pal[nd$name]
sname <- nd$name[match(E$s, nd$idx)]; tname <- nd$name[match(E$t, nd$idx)]
E$fill <- ifelse(sname == tname, pal[sname], "grey75")

w <- 0.025
rib <- do.call(rbind, lapply(seq_len(nrow(E)), function(i) {
  x0 <- nd$col[match(E$s[i], nd$idx)] + w; x1 <- nd$col[match(E$t[i], nd$idx)] - w
  tt <- seq(0, 1, length.out = 60); sm <- tt * tt * (3 - 2 * tt)
  top <- E$s_top[i] + (E$t_top[i] - E$s_top[i]) * sm
  bot <- top - E$v[i]
  xs  <- x0 + (x1 - x0) * tt
  data.frame(id = i, x = c(xs, rev(xs)), y = c(top, rev(bot)), fill = E$fill[i])
}))

nmax   <- max(nd$col)
nd$lab <- vapply(nd$name, function(s) paste(strwrap(s, 18), collapse = "\n"), "")
nd$lx  <- ifelse(nd$col == 1, nd$col - w - 0.02, nd$col + w + 0.02)   # left column: labels on left
nd$hj  <- ifelse(nd$col == 1, 1, 0)                                    # others: labels on right

# ===== 4. Plot =====
p <- ggplot() +
  geom_polygon(data = rib, aes(x, y, group = id, fill = fill), alpha = 0.45, colour = NA) +
  geom_rect(data = nd, aes(xmin = col - w, xmax = col + w, ymin = ymin, ymax = ymax, fill = fill),
            colour = "grey30", linewidth = 0.3) +
  geom_label(data = nd, aes(x = lx, y = (ymin + ymax) / 2, label = lab, hjust = hj),
             fill = "white", alpha = 0.85, linewidth = 0, size = 3.2, fontface = "bold",
             lineheight = 0.9, label.padding = unit(0.1, "lines")) +
  annotate("text", x = seq_len(nmax), y = H + gap * 1.6, label = periods[seq_len(nmax)],
           fontface = "bold", size = 4) +
  scale_fill_identity() +
  coord_cartesian(xlim = c(0.45, nmax + 0.55), clip = "off") +
  theme_void() + theme(plot.margin = margin(10, 20, 10, 20))

print(p)
ggsave("thematic_evolution.png", p, width = 9, height = 6.5, dpi = 600, bg = "white")
ggsave("thematic_evolution.pdf", p, width = 9, height = 6.5, bg = "white")
browseURL(file.path(getwd(), "thematic_evolution.png"))