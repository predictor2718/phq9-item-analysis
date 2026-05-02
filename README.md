# PHQ-9 Item & Response Time Analysis

Psychometric analysis of the **Patient Health Questionnaire-9 (PHQ-9)** depression screening instrument.  
Dataset: [Zenodo 10423537](https://zenodo.org/records/10423537) — N = 24,292, 9 items (0–3 scale), response times recorded per item.

## Structure

```
01_data_preparation.R   – load, clean, cap RT outliers (99th percentile), reshape to long
02_item_analysis.R      – item statistics, histograms, difficulty-discrimination plot
03_scale_analysis.R     – severity distribution, EFA (1 vs 2 factors), bifactor, reliability
04_response_times.R     – RT per item, RT by response category, RT~score correlations, RT by severity
setup.R                 – package installation
src_data/               – phq9.csv + items.txt (not tracked)
figures/                – key output figures (tracked)
```

## 2-Factor Structure

| Subscale | Items |
|---|---|
| Cognitive-Affective | Q1 anhedonia, Q2 depressed mood, Q6 worthlessness/guilt, Q7 concentration, Q9 suicidal ideation |
| Somatic | Q3 sleep, Q4 fatigue/energy, Q5 appetite, Q8 psychomotor |

---

## Item Analysis

### Difficulty & Discrimination

<img src="figures/totCorr.png" width="750">

All items show positive corrected item-total correlations (r = .11–.74).  
Q9 (suicidal ideation) and Q8 (psychomotor) are the easiest (lowest P) and least discriminating items.

---

## Scale Analysis

### Severity Distribution

<img src="figures/hist_severity.png" width="600">

69.5% of respondents score in the minimal range (0–4); the distribution is strongly right-skewed.

### Parallel Analysis / Scree

<img src="figures/scree.png" width="700">

### EFA: 1 vs 2 Factors

| Factors | RMSEA | TLI | CFI | BIC |
|---|---|---|---|---|
| 1 | .076 | .944 | .958 | 3491 |
| 2 | .049 | .976 | .987 | 949 |

The 2-factor oblimin solution fits substantially better (ΔBIC = 2542). Factor intercorrelation r = .75, indicating a strong general depression factor alongside separable Cognitive-Affective and Somatic components.

### EFA Factor Loadings

<img src="figures/fa_loadings.png" width="700">

### Bifactor Model (Schmid-Leiman)

<img src="figures/fa_bifactor.png" width="600">

- ω hierarchical (g-factor): **0.758** — substantial general depression variance
- ω total: **0.893**

### Reliability

<img src="figures/reliability.png" width="600">

| Scale | Cronbach's α | Split-Half |
|---|---|---|
| PHQ-9 Total | .881 | .897 |
| Cognitive-Affective | .800 | .812 |
| Somatic | .778 | .793 |

---

## Response Time Analysis

### Mean Response Time per Item

<img src="figures/rt_mean_per_item.png" width="800">

Q3 (sleep problems) and Q9 (suicidal ideation) show distinctly longer mean response times.

### RT Distribution per Item (Violin + Boxplot)

<img src="figures/rt_violin.png" width="850">

### RT by Response Category

<img src="figures/rt_by_response.png" width="850">

Higher severity responses ("Nearly every day") tend to take longer across most items — consistent with more deliberation or emotional engagement for clinically significant symptoms.

### RT Heatmap (Item × Response)

<img src="figures/rt_heatmap.png" width="700">

### RT ~ Response Score Correlation per Item

<img src="figures/rt_score_correlation.png" width="800">

All items show a significant positive correlation between response time and endorsement severity (all p < .001). The effect is strongest for Q3 sleep (r = .28), Q5 appetite (r = .25), and Q6 worthlessness (r = .23).

### RT by Depression Severity Group

<img src="figures/rt_by_severity.png" width="900">

Respondents with higher depression severity (Mod-Severe / Severe) show longer response times across most items, consistent with psychomotor slowing and increased symptom salience.

---

## Quick Start

```r
# install dependencies
source("setup.R")

# run full pipeline
source("01_data_preparation.R")
source("02_item_analysis.R")
source("03_scale_analysis.R")
source("04_response_times.R")
```

## Data Source

Rottmann, N. et al. (2024). PHQ-9 item-level data with response times. Zenodo.  
https://zenodo.org/records/10423537
