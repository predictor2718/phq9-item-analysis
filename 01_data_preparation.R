### Data Preparation
### Load PHQ-9 data with response times, clean, reshape to long format

library(tidyr)
library(dplyr)
library(tibble)

srcpath <- file.path(getwd(), "src_data")

raw <- read.csv(file.path(srcpath, "phq9.csv"), stringsAsFactors = FALSE)

### PHQ-9 subscale assignment (2-factor model: Kroenke et al. 2009)
### Cognitive-Affective: anhedonia, mood, guilt, concentration, suicidality
### Somatic: sleep, fatigue, appetite, psychomotor
subscales_2f <- list(
  CA = c(1, 2, 6, 7, 9),   # Cognitive-Affective
  SO = c(3, 4, 5, 8)        # Somatic
)

dimnames_map <- c(
  CA = "Cognitive-Affective",
  SO = "Somatic"
)

### item metadata
iteminfo <- read.table(file.path(srcpath, "items.txt"),
                       sep = "\t", quote = "", stringsAsFactors = FALSE,
                       col.names = c("itemid", "text")) %>%
  mutate(
    index   = as.numeric(sub("Q", "", itemid)),
    dimid   = case_when(
      index %in% subscales_2f$CA ~ "CA",
      index %in% subscales_2f$SO ~ "SO"
    ),
    dimname = dimnames_map[dimid],
    label   = paste0(itemid, ": ", substr(text, 1, 35), "...")
  )

### response columns
score_cols <- paste0("question", 1:9)
time_cols  <- paste0("time", 1:9)

### keep valid response range (0–3) and positive response times
itemdata_wide <- raw[, score_cols]
timedata_wide <- raw[, time_cols]
colnames(itemdata_wide) <- paste0("Q", 1:9)
colnames(timedata_wide) <- paste0("Q", 1:9)

valid_rows <- apply(itemdata_wide, 1, function(r) all(r >= 0 & r <= 3)) &
              apply(timedata_wide, 1, function(r) all(r > 0))
itemdata_wide <- itemdata_wide[valid_rows, ]
timedata_wide <- timedata_wide[valid_rows, ]

### cap extreme response times at 99th percentile per item (outlier removal)
for (col in colnames(timedata_wide)) {
  cap <- quantile(timedata_wide[[col]], 0.99)
  timedata_wide[[col]] <- pmin(timedata_wide[[col]], cap)
}

### long format: responses
itemdata <- itemdata_wide %>%
  rowid_to_column("userID") %>%
  mutate(userID = paste0("user_", userID)) %>%
  pivot_longer(-userID, names_to = "itemid", values_to = "value")

### long format: response times
timedata <- timedata_wide %>%
  rowid_to_column("userID") %>%
  mutate(userID = paste0("user_", userID)) %>%
  pivot_longer(-userID, names_to = "itemid", values_to = "rt")

### combined long format
longdata <- itemdata %>%
  left_join(timedata, by = c("userID", "itemid")) %>%
  left_join(iteminfo %>% select(itemid, dimid, dimname, text, label), by = "itemid") %>%
  mutate(
    value_label = factor(value,
      levels = 0:3,
      labels = c("Not at all", "Several days",
                 "More than half", "Nearly every day"))
  )

### total scores per person
scoresdata <- itemdata_wide %>%
  rowid_to_column("userID") %>%
  mutate(userID  = paste0("user_", userID),
         total   = rowSums(select(., -userID)),
         severity = cut(total, breaks = c(-1, 4, 9, 14, 19, 27),
                        labels = c("Minimal (0–4)", "Mild (5–9)",
                                   "Moderate (10–14)", "Mod-Severe (15–19)",
                                   "Severe (20–27)")))

dimensions <- names(dimnames_map)

outputpath <- file.path(getwd(), "output_data")
dir.create(outputpath, showWarnings = FALSE)
dir.create(file.path(outputpath, "itemstatistics"), showWarnings = FALSE)
dir.create(file.path(outputpath, "dimstatistics"), showWarnings = FALSE)
dir.create(file.path(outputpath, "response_times"), showWarnings = FALSE)

cat("Data preparation complete.\n")
cat(paste0("  N = ", nrow(itemdata_wide), " participants\n"))
cat(paste0("  9 items, scale 0–3, response times in seconds\n"))
cat(paste0("  Severity: ",
           paste(table(scoresdata$severity), collapse = " | "), "\n"))
