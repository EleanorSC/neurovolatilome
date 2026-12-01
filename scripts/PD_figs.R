library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(forcats)
library(scales)
library(patchwork)
library(tibble)
library(wesanderson)

pd <- voc_final %>%
  filter(str_detect(
    coalesce(Candidate_disorder, ""),
    regex("Parkinson", ignore_case = TRUE)
  )) %>%
  mutate(
    PMID = as.character(PMID),
    Year = as.integer(as.character(Year)),
    Study = paste0(First_author, " et al. (", Year, ")"),
    Study_ID = case_when(
      !is.na(PMID) & PMID != "" ~ PMID,
      TRUE ~ DOI
    )
  ) %>%
  distinct(Study_ID, .keep_all = TRUE)

pd_characteristics <- tribble(
  ~Study_ID, ~N_total, ~N_PD, ~N_HC, ~N_disease, ~N_prodromal, ~Design,
  
  "23067372", 57,   NA,  NA,  NA,  0, "Cross-sectional",
  "26168044", 53,   NA,  NA,  NA,  0, "Cross-sectional",
  "25511331", 97,   44,  37,  16,  0, "Cross-sectional",
  "27591074", 68,   34,  34,   0,  0, "Cross-sectional",
  "28771180", NA,   NA,  NA,  NA,  0, "Cross-sectional",
  "28000444", 1404, NA,  NA,  NA,  0, "Cross-sectional",
  "29989795", 48,   29,  19,   0,  0, "Cross-sectional",
  "31041379", 64,   43,  21,   0,  0, "Cross-sectional",
  "32161568", 40,   27,  13,   0,  0, "Cross-sectional",
  "32154946", 71,   38,  33,   0,  0, "Cross-sectional",
  "33557896", 111,  55,  56,   0,  0, "Cross-sectional",
  "33935107", 117,  46,  46,  25,  0, "Cross-sectional",
  "33655068", 129, 100,  29,   0,  0, "Cross-sectional",
  "33274480", 200, 104,  96,   0,  0, "Cross-sectional",
  "34996879", 181,  96,  85,   0,  0, "Cross-sectional",
  "35045378", 85,   35,  NA,  NA,  0, "Cross-sectional",
  "35155895", 87,   43,  44,   0,  0, "Cross-sectional",
  "35147553", 214, 177,  37,   0,  0, "Longitudinal",
  "35654277", NA,   NA,  NA,  NA,  0, "Cross-sectional",
  "34996385", 100,  50,  50,   0,  0, "Cross-sectional",
  "35607987", 128,  95,  33,   0,  0, "Cross-sectional",
  "37460569", 109,  37,  35,  37,  0, "Cross-sectional",
  "36690885", NA,   NA,  NA,  NA,  0, "Cross-sectional",
  "38009830", 250, 121, 129,   0,  0, "Cross-sectional",
  "38561921", 146,  40,  35,  42, 29, "Cross-sectional",
  "10.1016/j.microc.2024.112381",
  NA,   NA,  NA,  NA, NA, "Unclear",
  "40664681", 83,   46,  28,   0,  9, "Longitudinal",
  "40107845", 970,  69, 718, 183,  0, "Cross-sectional",
  "42144707", 342, 103, 239,   0,  0, "Cross-sectional"
)

pd_characteristics <- pd_characteristics %>%
  rows_update(
    tibble(
      Study_ID = "28000444",
      N_total = 97,
      N_PD = 44,
      N_HC = 37,
      N_disease = 16,
      N_prodromal = 0
    ),
    by = "Study_ID"
  )

pd <- pd %>%
  left_join(pd_characteristics, by = "Study_ID")

pd <- pd %>%
  mutate(
    Comparator_design = case_when(
      Study_ID %in% c(
        "38561921", "40664681"
      ) ~ "Prodromal and established disease",
      
      Study_ID %in% c(
        "23067372", "26168044", "25511331",
        "28771180", "28000444", "33935107",
        "35654277", "37460569", "40107845"
      ) ~ "Multi-disease case-control",
      
      Study_ID %in% c(
        "32161568", "35607987"
      ) ~ "Case-control with PD subgroups",
      
      Design == "Unclear" ~ "Unclear",
      
      TRUE ~ "PD-control comparison"
    ),
    
    Analytical_approach = case_when(
      Study_ID %in% c(
        "27591074", "32161568", "32154946",
        "33557896", "33935107", "34996879",
        "34996385", "35607987", "37460569",
        "38561921"
      ) ~ "Targeted SCFA profiling",
      
      Study_ID %in% c(
        "35654277", "36690885"
      ) ~ "Targeted multi-metabolite profiling",
      
      Study_ID %in% c(
        "31041379", "33655068", "33274480",
        "35045378", "40664681", "42144707"
      ) ~ "Broad metabolomic profiling",
      
      Study_ID %in% c(
        "23067372", "26168044", "25511331",
        "28771180", "28000444", "29989795",
        "35155895", "35147553", "38009830"
      ) ~ "Volatile fingerprinting / sensors",
      
      Study_ID == "40107845" ~
        "VOC discovery and targeted validation",
      
      TRUE ~ "Unclear"
    ),
    
    VOC_specimen = case_when(
      Study_ID %in% c(
        "23067372", "26168044", "25511331",
        "28771180", "28000444", "29989795",
        "35147553", "40107845", "42144707"
      ) ~ "Breath",
      
      Study_ID %in% c(
        "31041379", "33655068", "35155895",
        "38009830", "40664681",
        "10.1016/j.microc.2024.112381"
      ) ~ "Sebum",
      
      Study_ID %in% c(
        "27591074", "32161568", "33557896",
        "33274480", "35045378", "37460569",
        "38561921"
      ) ~ "Stool",
      
      Study_ID %in% c(
        "32154946", "33935107", "35654277",
        "34996385", "36690885"
      ) ~ "Blood",
      
      Study_ID %in% c(
        "34996879", "35607987"
      ) ~ "Stool and blood",
      
      TRUE ~ "Unclear"
    )
  )




View(pd)
theme_pd <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(
      face = "bold", size = 14
    ),
    plot.subtitle = element_text(
      colour = "grey40", size = 10
    ),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.caption = element_text(
      colour = "grey45", hjust = 0
    )
  )

specimen_cols <- c(
  "Breath"          = "#3B9AB2",
  "Sebum"           = "#E88B32",
  "Stool"           = "#79513A",
  "Blood"           = "#B52B32",
  "Stool and blood" = "#8073AC",
  "Unclear"         = "#BDBDBD"
)

population_cols <- c(
  "Parkinson's disease" = "#3B9AB2",
  "Healthy controls"    = "#D5D5D5",
  "Disease controls"    = "#E1AF00",
  "Prodromal iRBD"      = "#F21A00",
  "Unclassified"       = "#999999"
)

design_cols <- c(
  "Cross-sectional" = "#3B9AB2",
  "Longitudinal"    = "#E1AF00",
  "Unclear"         = "#BDBDBD"
)

p_design <- pd %>%
  count(Design) %>%
  mutate(Percentage = n / sum(n)) %>%
  ggplot(aes(
    x = fct_reorder(Design, n),
    y = n,
    fill = Design
  )) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(n, " (", percent(
      Percentage, accuracy = 0.1
    ), ")")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_fill_manual(values = design_cols) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.3))
  ) +
  labs(
    title = "Study design",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_pd +
  theme(legend.position = "none")

p_comparator <- pd %>%
  count(Comparator_design) %>%
  ggplot(aes(
    fct_reorder(Comparator_design, n), n
  )) +
  geom_col(fill = "#3B9AB2", width = 0.65) +
  geom_text(aes(label = n), hjust = -0.3) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Study population and comparator design",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_pd

p_approach <- pd %>%
  count(Analytical_approach) %>%
  ggplot(aes(
    fct_reorder(Analytical_approach, n), n
  )) +
  geom_col(fill = "#78B7C5", width = 0.65) +
  geom_text(aes(label = n), hjust = -0.3) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Analytical approach",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_pd

p_design / p_comparator / p_approach

p_design <- pd %>%
  count(Design) %>%
  mutate(Percentage = n / sum(n)) %>%
  ggplot(aes(
    x = fct_reorder(Design, n),
    y = n,
    fill = Design
  )) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(n, " (", percent(
      Percentage, accuracy = 0.1
    ), ")")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_fill_manual(values = design_cols) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.3))
  ) +
  labs(
    title = "Study design",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_pd +
  theme(legend.position = "none")

p_comparator <- pd %>%
  count(Comparator_design) %>%
  ggplot(aes(
    fct_reorder(Comparator_design, n), n
  )) +
  geom_col(fill = "#3B9AB2", width = 0.65) +
  geom_text(aes(label = n), hjust = -0.3) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Study population and comparator design",
    x = NULL,
    y = "Number of publications"
  ) +
  theme_pd

pd_population <- pd %>%
  filter(!is.na(N_total)) %>%
  mutate(
    N_unclassified = N_total -
      rowSums(
        across(c(N_PD, N_HC, N_disease, N_prodromal)),
        na.rm = TRUE
      )
  ) %>%
  pivot_longer(
    cols = c(
      N_PD, N_HC, N_disease,
      N_prodromal, N_unclassified
    ),
    names_to = "Population",
    values_to = "N"
  ) %>%
  filter(!is.na(N), N > 0) %>%
  mutate(
    Population = recode(
      Population,
      N_PD = "Parkinson's disease",
      N_HC = "Healthy controls",
      N_disease = "Disease controls",
      N_prodromal = "Prodromal iRBD",
      N_unclassified = "Unclassified"
    ),
    Population = factor(
      Population,
      levels = names(population_cols)
    )
  )

p_population <- ggplot(
  pd_population,
  aes(
    x = fct_reorder(Study, N_total),
    y = N,
    fill = Population
  )
) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  coord_flip() +
  scale_fill_manual(values = population_cols) +
  labs(
    title = "Composition of study populations",
    subtitle = "Participant counts across PD-associated VOC investigations",
    x = NULL,
    y = "Number of participants",
    caption = "Unclassified: participant subgroup counts not reported in the abstract."
  ) +
  theme_pd

p_population

p_population +
  geom_text(
    aes(label = ifelse(N >= 20, N, "")),
    position = position_stack(
      vjust = 0.5,
      reverse = TRUE
    ),
    size = 3,
    colour = "black"
  )