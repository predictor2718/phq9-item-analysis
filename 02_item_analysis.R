### Item Analysis
### Item descriptives, histograms, corrected item-total correlations,
### difficulty-discrimination plots

if (!exists("itemdata")) source("01_data_preparation.R")

library(ggplot2)
library(ggrepel)
library(scales)

### ── Item statistics ──────────────────────────────────────────────────────────

itemstatistics <- longdata %>%
  group_by(userID, dimid) %>%
  mutate(dimvalue = sum(value)) %>%
  ungroup() %>%
  group_by(itemid) %>%
  summarise(
    N       = n(),
    M       = mean(value),
    SD      = sd(value),
    TotCorr = cor(value, rowSums(itemdata_wide) - value),
    .groups = "drop"
  ) %>%
  mutate(P = M / 3)

cat("Item statistics:\n")
print(as.data.frame(itemstatistics), row.names = FALSE)

### ── Item histograms ──────────────────────────────────────────────────────────

response_labels <- c("0\nNot at all", "1\nSeveral\ndays",
                     "2\nMore than\nhalf", "3\nNearly\nevery day")

for (item in paste0("Q", 1:9)) {
  hist_data <- longdata %>%
    filter(itemid == item) %>%
    group_by(value) %>%
    summarise(N = n(), .groups = "drop") %>%
    mutate(rel = N / sum(N))

  itemtext <- iteminfo$text[iteminfo$itemid == item]

  p <- ggplot(hist_data) +
    geom_bar(stat = "identity", aes(x = value, y = rel), fill = "#1a0a4a") +
    theme_bw() +
    scale_y_continuous(labels = percent_format()) +
    scale_x_continuous(breaks = 0:3, labels = response_labels) +
    labs(x = NULL, y = "Relative Frequency") +
    ggtitle(paste0(item, ": ", itemtext))

  ggsave(p, filename = file.path(outputpath, "itemstatistics",
                                  paste0("hist-", item, ".png")),
         width = 7, height = 4)
}

cat("Item histograms saved.\n")

### ── Difficulty-discrimination plot ──────────────────────────────────────────

quadY   <- function(a, x) a * x^2 + (-a) * x
quadReg <- function(x, y) {
  possible_as <- seq(-4, -0.01, 0.01)
  errors <- sapply(possible_as, function(a) mean((y - quadY(a, x))^2))
  possible_as[which.min(errors)]
}

totcorr_data <- itemstatistics %>%
  left_join(iteminfo %>% select(itemid, dimname), by = "itemid")

paraLine <- data.frame(x = seq(0, 1, 0.01))
paraLine$y <- quadY(quadReg(totcorr_data$P, totcorr_data$TotCorr), paraLine$x)

dim_colors_item <- c("Cognitive-Affective" = "#5B8ED6", "Somatic" = "#E07B39")

p <- ggplot(totcorr_data, aes(x = P, y = TotCorr, colour = dimname)) +
  geom_line(data = paraLine, aes(x = x, y = y),
            color = "#4CAF50", linewidth = 0.8, inherit.aes = FALSE) +
  geom_point(size = 3) +
  geom_label_repel(aes(label = itemid), size = 3.2, max.overlaps = 20,
                   show.legend = FALSE) +
  scale_colour_manual(values = dim_colors_item) +
  theme_bw() +
  labs(x = "Item Difficulty (P)", y = "Corrected Item-Total Correlation",
       colour = "Subscale") +
  ggtitle("PHQ-9: Item Difficulty vs. Discrimination")

ggsave(p, filename = file.path(outputpath, "itemstatistics", "totCorr.png"),
       width = 8, height = 6)

cat("Difficulty-discrimination plot saved.\n")
