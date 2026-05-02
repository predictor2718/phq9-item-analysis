### Scale Analysis
### Scale intercorrelations, EFA (1 vs 2 factor), bifactor, reliability

if (!exists("itemdata")) source("01_data_preparation.R")

library(ggplot2)
library(ggrepel)
library(moments)
library(psych)
library(nFactors)
library(scales)

dim_colors <- c("Cognitive-Affective" = "#5B8ED6", "Somatic" = "#E07B39")

### ── Total score distribution ────────────────────────────────────────────────

severity_colors <- c(
  "Minimal (0–4)"       = "#4CAF50",
  "Mild (5–9)"          = "#FFC107",
  "Moderate (10–14)"    = "#FF9800",
  "Mod-Severe (15–19)"  = "#F44336",
  "Severe (20–27)"      = "#9C27B0"
)

p_total <- scoresdata %>%
  group_by(severity) %>%
  summarise(N = n(), .groups = "drop") %>%
  mutate(rel = N / sum(N)) %>%
  ggplot(aes(x = severity, y = rel, fill = severity)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = severity_colors) +
  scale_y_continuous(labels = percent_format()) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 15, hjust = 1),
        legend.position = "none") +
  labs(x = NULL, y = "Proportion") +
  ggtitle("PHQ-9 Total Score — Severity Distribution")

ggsave(p_total, filename = file.path(outputpath, "dimstatistics", "hist_severity.png"),
       width = 7, height = 5)

cat("Severity distribution saved.\n")

### ── Scale intercorrelation ──────────────────────────────────────────────────

subscoredata <- longdata %>%
  group_by(userID, dimid) %>%
  summarise(score = sum(value), .groups = "drop") %>%
  pivot_wider(names_from = dimid, values_from = score) %>%
  select(-userID)

corrmatrix <- cor(as.matrix(subscoredata))
corrdata <- as.data.frame(corrmatrix) %>%
  rownames_to_column("dim1") %>%
  pivot_longer(-dim1, names_to = "dim2", values_to = "corr") %>%
  mutate(
    Dim1 = c(CA = "Cognitive-Affective", SO = "Somatic")[dim1],
    Dim2 = c(CA = "Cognitive-Affective", SO = "Somatic")[dim2]
  )

corrplot <- ggplot(corrdata, aes(x = Dim1, y = Dim2, fill = corr)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", corr)), size = 5) +
  scale_fill_gradient2(low = "#2166ac", high = "#b2182b", mid = "white",
                       midpoint = 0, limit = c(-1, 1), name = "r") +
  theme_minimal() +
  theme(axis.title = element_blank()) +
  ggtitle("Subscale Intercorrelation") +
  coord_fixed()

ggsave(corrplot, filename = file.path(outputpath, "dimstatistics", "dimcorrelation.png"),
       width = 5, height = 4)

cat("Correlation plot saved.\n")

### ── Parallel analysis & scree ───────────────────────────────────────────────

set.seed(42)
ev <- eigen(cor(itemdata_wide))
ap <- parallel(subject = nrow(itemdata_wide), var = ncol(itemdata_wide),
               rep = 100, cent = 0.05)
nS <- nScree(x = ev$values, aparallel = ap$eigen$qevpea)

png(file.path(outputpath, "dimstatistics", "scree.png"),
    width = 900, height = 650, res = 120)
plotnScree(nS)
dev.off()

cat("Scree plot saved.\n")

### ── EFA: 1 vs 2 factors ─────────────────────────────────────────────────────

cat("Fitting 1-factor EFA...\n")
fa1 <- fa(itemdata_wide, nfactors = 1, rotate = "none",    fm = "ml")
cat("Fitting 2-factor EFA...\n")
fa2 <- fa(itemdata_wide, nfactors = 2, rotate = "oblimin", fm = "ml")

fitcomparison <- data.frame(
  Factors = c(1, 2),
  RMSEA   = c(fa1$RMSEA[1], fa2$RMSEA[1]),
  TLI     = c(fa1$TLI,      fa2$TLI),
  CFI     = c(fa1$CFI,      fa2$CFI),
  BIC     = c(fa1$BIC,      fa2$BIC)
)

cat("\nEFA Fit Comparison (1 vs 2 factors):\n")
print(fitcomparison, row.names = FALSE, digits = 3)
cat(paste0("Factor intercorrelation (2-factor): r = ",
           round(fa2$Phi[1, 2], 3), "\n"))

### ── Factor loadings scatter ────────────────────────────────────────────────

factor_dim_map2 <- as.data.frame(unclass(fa2$loadings)) %>%
  rownames_to_column("itemid") %>%
  left_join(iteminfo %>% select(itemid, dimid), by = "itemid") %>%
  pivot_longer(starts_with("ML"), names_to = "factor", values_to = "loading") %>%
  group_by(factor, dimid) %>%
  summarise(mean_abs = mean(abs(loading)), .groups = "drop") %>%
  group_by(factor) %>%
  slice_max(mean_abs, n = 1) %>%
  select(factor, mapped_dimid = dimid)

factor_label_map2 <- factor_dim_map2 %>%
  mutate(factor_label = dimnames_map[mapped_dimid]) %>%
  select(factor, factor_label, mapped_dimid)

fcal2 <- as.data.frame(unclass(fa2$loadings)) %>%
  rownames_to_column("itemid") %>%
  left_join(iteminfo %>% select(itemid, dimid, dimname), by = "itemid") %>%
  pivot_longer(starts_with("ML"), names_to = "factor", values_to = "loading") %>%
  left_join(factor_label_map2, by = "factor") %>%
  mutate(showlabel   = (dimid == mapped_dimid),
         factor_label = factor(factor_label,
                               levels = unique(factor_label[order(factor)])))

scatter_loadings <- ggplot(fcal2, aes(x = factor_label, y = loading, colour = dimname)) +
  geom_point(size = 3, alpha = 0.9) +
  geom_label_repel(aes(label = ifelse(showlabel, itemid, "")),
                   size = 3.2, max.overlaps = 20, show.legend = FALSE) +
  scale_colour_manual(values = dim_colors) +
  theme_bw() +
  labs(x = "Factor", y = "Factor Loading", colour = "Subscale") +
  ggtitle("EFA Factor Loadings — 2-Factor Solution (Oblimin)")

ggsave(scatter_loadings,
       filename = file.path(outputpath, "dimstatistics", "fa_loadings.png"),
       width = 8, height = 6)

cat("Factor loadings plot saved.\n")

### ── Bifactor model ──────────────────────────────────────────────────────────

cat("Fitting bifactor model...\n")
item_order <- c(paste0("Q", subscales_2f$CA), paste0("Q", subscales_2f$SO))
omega_result <- omega(itemdata_wide[, item_order], nfactors = 2, plot = FALSE)

cat(paste0("  omega hierarchical (g): ", round(omega_result$omega_h,   3), "\n"))
cat(paste0("  omega total:            ", round(omega_result$omega.tot, 3), "\n"))

bf_loadings <- as.data.frame(omega_result$schmid$sl) %>%
  rownames_to_column("itemid") %>%
  left_join(iteminfo %>% select(itemid, dimname), by = "itemid") %>%
  pivot_longer(c("g", "F1*", "F2*"),
               names_to = "factor", values_to = "loading") %>%
  mutate(
    factor = recode(factor,
      "g"   = "General (g)",
      "F1*" = "Cognitive-Affective",
      "F2*" = "Somatic"),
    factor = factor(factor,
                    levels = c("General (g)", "Cognitive-Affective", "Somatic")),
    itemid = factor(itemid, levels = rev(item_order))
  )

bf_plot <- ggplot(bf_loadings, aes(x = factor, y = itemid, fill = loading)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.2f", loading)),
            size = 3,
            colour = ifelse(abs(bf_loadings$loading) > 0.35, "white", "grey30")) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b",
                       midpoint = 0, limit = c(-0.8, 0.9),
                       oob = squish, name = "Loading") +
  facet_grid(dimname ~ ., scales = "free_y", space = "free_y") +
  theme_minimal() +
  theme(axis.text.y  = element_text(size = 9),
        strip.text.y = element_text(size = 9, face = "bold", angle = 0),
        panel.grid   = element_blank()) +
  labs(x = NULL, y = NULL) +
  ggtitle("Bifactor Model: General Depression + CA/Somatic Group Factors")

ggsave(bf_plot, filename = file.path(outputpath, "dimstatistics", "fa_bifactor.png"),
       width = 7, height = 7)

cat("Bifactor plot saved.\n")

### ── Reliability ──────────────────────────────────────────────────────────────

reltable <- data.frame(dimid = character(), Dimension = character(),
                       Cronbach = numeric(), SplitHalf = numeric())

for (d in c("full", dimensions)) {
  items_d <- if (d == "full") paste0("Q", 1:9) else
             paste0("Q", subscales_2f[[d]])
  name_d  <- if (d == "full") "PHQ-9 Total" else dimnames_map[d]

  ca <- psych::alpha(itemdata_wide[, items_d], check.keys = FALSE)
  sh <- splitHalf(itemdata_wide[, items_d])

  reltable <- reltable %>% add_row(
    dimid     = d,
    Dimension = name_d,
    Cronbach  = ca$total$raw_alpha,
    SplitHalf = sh$maxrb
  )
}

cat("\nReliability:\n")
print(as.data.frame(reltable), row.names = FALSE)

relplot <- reltable %>%
  pivot_longer(c(Cronbach, SplitHalf), names_to = "Typ", values_to = "rel") %>%
  ggplot(aes(x = Dimension, y = rel, colour = Typ)) +
  geom_point(size = 4) +
  theme_bw() +
  scale_y_continuous(limits = c(0.5, 1), breaks = seq(0.5, 1, 0.1)) +
  scale_colour_discrete(labels = c(Cronbach = "Cronbach's α",
                                   SplitHalf = "Split-Half")) +
  labs(x = NULL, y = "Reliability", colour = NULL) +
  ggtitle("Internal Consistency and Split-Half Reliability")

ggsave(relplot, filename = file.path(outputpath, "dimstatistics", "reliability.png"),
       width = 7, height = 5)

cat("Reliability plot saved.\n")
