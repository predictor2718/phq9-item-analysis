### Response Time Analysis
### Mean RT per item, RT by response category, RT ~ score correlation,
### RT distribution, RT vs depression severity

if (!exists("longdata")) source("01_data_preparation.R")

library(ggplot2)
library(ggrepel)
library(scales)
library(dplyr)
library(forcats)

dim_colors <- c("Cognitive-Affective" = "#5B8ED6", "Somatic" = "#E07B39")

### ── Mean response time per item ─────────────────────────────────────────────

rt_per_item <- longdata %>%
  group_by(itemid, text, dimname) %>%
  summarise(
    mean_rt = mean(rt),
    median_rt = median(rt),
    sd_rt = sd(rt),
    .groups = "drop"
  ) %>%
  mutate(itemid = factor(itemid, levels = paste0("Q", 1:9)))

p_mean_rt <- ggplot(rt_per_item, aes(x = itemid, y = mean_rt, fill = dimname)) +
  geom_bar(stat = "identity", width = 0.65) +
  geom_errorbar(aes(ymin = mean_rt - sd_rt / sqrt(nrow(itemdata_wide)),
                    ymax = mean_rt + sd_rt / sqrt(nrow(itemdata_wide))),
                width = 0.2) +
  geom_text(aes(label = sprintf("%.1fs", mean_rt)),
            vjust = -0.5, size = 3.2) +
  scale_fill_manual(values = dim_colors) +
  theme_bw() +
  labs(x = NULL, y = "Mean Response Time (seconds)", fill = "Subscale") +
  ggtitle("Mean Response Time per PHQ-9 Item") +
  theme(axis.text.x = element_text(size = 10))

ggsave(p_mean_rt,
       filename = file.path(outputpath, "response_times", "rt_mean_per_item.png"),
       width = 9, height = 5)

cat("Mean RT per item plot saved.\n")

### ── RT distribution per item (violin + median) ─────────────────────────────

p_rt_violin <- ggplot(longdata, aes(x = factor(itemid, levels = paste0("Q", 1:9)),
                                    y = rt, fill = dimname)) +
  geom_violin(trim = TRUE, alpha = 0.8, scale = "width") +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  scale_fill_manual(values = dim_colors) +
  scale_y_continuous(limits = c(0, quantile(longdata$rt, 0.97))) +
  theme_bw() +
  labs(x = NULL, y = "Response Time (seconds)", fill = "Subscale") +
  ggtitle("Response Time Distribution per Item")

ggsave(p_rt_violin,
       filename = file.path(outputpath, "response_times", "rt_violin.png"),
       width = 10, height = 6)

cat("RT violin plot saved.\n")

### ── RT by response category per item ───────────────────────────────────────
### Key question: do people take longer when endorsing higher severity responses?

rt_by_response <- longdata %>%
  group_by(itemid, value_label) %>%
  summarise(mean_rt = mean(rt), n = n(), .groups = "drop") %>%
  left_join(iteminfo %>% select(itemid, dimname), by = "itemid") %>%
  mutate(itemid = factor(itemid, levels = paste0("Q", 1:9)))

response_colors <- c(
  "Not at all"      = "#4CAF50",
  "Several days"    = "#FFC107",
  "More than half"  = "#FF9800",
  "Nearly every day"= "#F44336"
)

p_rt_response <- ggplot(rt_by_response,
                        aes(x = itemid, y = mean_rt,
                            colour = value_label, group = value_label)) +
  geom_line(linewidth = 0.9, alpha = 0.85) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = response_colors) +
  theme_bw() +
  labs(x = NULL, y = "Mean Response Time (seconds)",
       colour = "Response") +
  ggtitle("Mean Response Time by Answer Category per Item")

ggsave(p_rt_response,
       filename = file.path(outputpath, "response_times", "rt_by_response.png"),
       width = 10, height = 6)

cat("RT by response category plot saved.\n")

### ── RT heatmap: item × response category ───────────────────────────────────

p_rt_heatmap <- ggplot(rt_by_response,
                       aes(x = value_label, y = fct_rev(itemid), fill = mean_rt)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.1f", mean_rt)), size = 3) +
  scale_fill_gradient(low = "#ffffcc", high = "#b2182b", name = "RT (s)") +
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.text  = element_text(size = 9)) +
  labs(x = "Response Category", y = NULL) +
  ggtitle("Mean Response Time Heatmap (Item × Response)")

ggsave(p_rt_heatmap,
       filename = file.path(outputpath, "response_times", "rt_heatmap.png"),
       width = 8, height = 6)

cat("RT heatmap saved.\n")

### ── Correlation: item response time vs. answer ──────────────────────────────

rt_score_corr <- longdata %>%
  group_by(itemid) %>%
  summarise(
    r_rt_score = cor(rt, value),
    p_value    = cor.test(rt, value)$p.value,
    .groups    = "drop"
  ) %>%
  left_join(iteminfo %>% select(itemid, dimname, text), by = "itemid") %>%
  mutate(
    itemid    = factor(itemid, levels = paste0("Q", 1:9)),
    sig_label = ifelse(p_value < .001, "***",
                ifelse(p_value < .01,  "**",
                ifelse(p_value < .05,  "*", "ns")))
  )

cat("\nCorrelation RT ~ score per item:\n")
print(as.data.frame(rt_score_corr %>% select(itemid, r_rt_score, p_value, sig_label)),
      row.names = FALSE, digits = 3)

p_rt_corr <- ggplot(rt_score_corr, aes(x = itemid, y = r_rt_score, fill = dimname)) +
  geom_bar(stat = "identity", width = 0.65) +
  geom_text(aes(label = sig_label),
            vjust = ifelse(rt_score_corr$r_rt_score >= 0, -0.3, 1.3),
            size = 4) +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  scale_fill_manual(values = dim_colors) +
  theme_bw() +
  labs(x = NULL, y = "Pearson r (RT ~ Response Score)", fill = "Subscale") +
  ggtitle("Correlation: Response Time vs. Answer Severity per Item")

ggsave(p_rt_corr,
       filename = file.path(outputpath, "response_times", "rt_score_correlation.png"),
       width = 9, height = 5)

cat("RT-score correlation plot saved.\n")

### ── Mean RT by total severity group ─────────────────────────────────────────

rt_by_severity <- longdata %>%
  left_join(scoresdata %>% select(userID, severity), by = "userID") %>%
  group_by(severity, itemid) %>%
  summarise(mean_rt = mean(rt), .groups = "drop") %>%
  left_join(iteminfo %>% select(itemid, dimname), by = "itemid") %>%
  mutate(itemid = factor(itemid, levels = paste0("Q", 1:9)))

severity_colors <- c(
  "Minimal (0–4)"       = "#4CAF50",
  "Mild (5–9)"          = "#FFC107",
  "Moderate (10–14)"    = "#FF9800",
  "Mod-Severe (15–19)"  = "#F44336",
  "Severe (20–27)"      = "#9C27B0"
)

p_rt_severity <- ggplot(rt_by_severity,
                        aes(x = itemid, y = mean_rt,
                            colour = severity, group = severity)) +
  geom_line(linewidth = 0.9, alpha = 0.85) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = severity_colors) +
  theme_bw() +
  labs(x = NULL, y = "Mean Response Time (seconds)", colour = "Severity Group") +
  ggtitle("Mean Response Time per Item by Depression Severity Group")

ggsave(p_rt_severity,
       filename = file.path(outputpath, "response_times", "rt_by_severity.png"),
       width = 11, height = 6)

cat("RT by severity group plot saved.\n")
cat("\nAll response time analyses complete.\n")
