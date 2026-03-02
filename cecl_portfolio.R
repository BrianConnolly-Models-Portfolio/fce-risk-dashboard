### CECL Portfolio

# ============================================================
# CECL & Stress Testing Model — Agri-Business Portfolio
# Author:  Brian Connolly
# Date:    2026
# Purpose: Synthetic FCE-style portfolio for CECL modeling,
#          stress testing, and risk analytics demonstration
# ============================================================


# ============================================================
# CECL & Stress Testing Model — Agri-Business Portfolio
# Step 1: Synthetic Portfolio Generation
# ============================================================

# Clean slate
rm(list = ls())
gc()

# Options
options(scipen = 999, digits = 4)
set.seed(42)  # Makes random data reproducible — same result every run

# Libraries
library(tidyverse)
library(scales)
library(gt)
library(data.table)



# ============================================================
# Portfolio Parameters
# ============================================================

n_loans <- 500  # Total number of loans

# Loan segment mix — calibrated to FCE's profile
# Dairy is intentionally weighted at 25% per hiring manager guidance
segment_mix <- c(
  "Dairy"              = 0.25,
  "Row Crop"           = 0.22,
  "Livestock"          = 0.13,
  "Timber/Forest"      = 0.10,
  "Fishing/Aquaculture"= 0.08,
  "Agri-Business"      = 0.12,
  "Greenhouse/Nursery" = 0.05,
  "Other Ag"           = 0.05
)

# Northeast states in FCE's 8-state territory
states <- c("ME", "NH", "VT", "MA", "CT", "RI", "NY", "NJ")

# State weights — NY and VT are heavy dairy/ag states
state_weights <- c(0.20, 0.08, 0.18, 0.10, 0.08, 0.04, 0.22, 0.10)

# ============================================================
# Generate Synthetic Loan Portfolio
# ============================================================

portfolio <- tibble(
  
  # --- Loan Identifiers ---
  loan_id   = paste0("FCE-", str_pad(1:n_loans, 5, pad = "0")),
  vintage   = sample(2015:2024, n_loans, replace = TRUE),  # Year loan was originated
  
  # --- Borrower Attributes ---
  segment   = sample(names(segment_mix), n_loans, replace = TRUE,
                     prob = segment_mix),
  state     = sample(states, n_loans, replace = TRUE,
                     prob = state_weights),
  
  # Generational farm flag — FCE prides itself on multi-gen relationships
  generational = sample(c(TRUE, FALSE), n_loans, replace = TRUE,
                        prob = c(0.45, 0.55)),
  
  years_client = case_when(
    generational == TRUE  ~ sample(20:75, n_loans, replace = TRUE),
    generational == FALSE ~ sample(1:19,  n_loans, replace = TRUE)
  ),
  
  
  
  
  
  
  # --- Loan Financials ---
  # Loan sizes vary by segment — dairy and agri-business tend to be larger
  loan_amount = case_when(
    segment == "Dairy"               ~ round(runif(n_loans, 250000, 3500000), -3),
    segment == "Agri-Business"       ~ round(runif(n_loans, 200000, 2500000), -3),
    segment == "Row Crop"            ~ round(runif(n_loans, 100000, 1500000), -3),
    segment == "Timber/Forest"       ~ round(runif(n_loans, 75000,  1000000), -3),
    segment == "Livestock"           ~ round(runif(n_loans, 100000, 1200000), -3),
    segment == "Fishing/Aquaculture" ~ round(runif(n_loans, 50000,   800000), -3),
    TRUE                             ~ round(runif(n_loans, 50000,   600000), -3)
  ),
  
  # Outstanding balance — what's actually owed today (80-100% of original)
  outstanding_balance = round(loan_amount * runif(n_loans, 0.60, 1.00), -2),
  
  # Loan-to-Value ratio — how much loan relative to collateral value
  # Lower LTV = better secured = less risky
  ltv = round(runif(n_loans, 0.35, 0.90), 2),
  
  # Interest rate on the loan
  interest_rate = round(runif(n_loans, 0.045, 0.085), 4),
  
  # Debt Service Coverage Ratio — income / debt payments
  # DSCR > 1.2 is generally considered healthy; below 1.0 means can't cover payments
  dscr = round(rnorm(n_loans, mean = 1.35, sd = 0.30), 2),
  
  # Credit score (internal risk rating mapped to 500-850 range)
  credit_score = round(rnorm(n_loans, mean = 680, sd = 65)),
  
  # Loan term in years
  loan_term_years = sample(c(5, 7, 10, 15, 20, 25, 30), n_loans, replace = TRUE,
                           prob = c(0.05, 0.10, 0.20, 0.25, 0.20, 0.12, 0.08))
)







# ============================================================
# Add Loan Participation Flags to Portfolio
# ============================================================

# Outside regions FCE would buy participations from
outside_regions <- c(
  "Midwest - Grain",
  "Southeast - Poultry",
  "Mid-Atlantic - Mixed Ag",
  "Great Plains - Cattle",
  "Pacific Northwest - Specialty Crops"
)

portfolio <- portfolio %>%
  mutate(
    
    # Participation type — majority are FCE-originated (held in full)
    participation_type = sample(
      c("Held in Full", "Participated Out", "Participated In"),
      n_loans,
      replace = TRUE,
      prob    = c(0.70, 0.15, 0.15)  # 70% pure FCE, 15% sold, 15% bought
    ),
    
    # For participated-out loans: what % did FCE retain?
    # FCE keeps majority but shares risk — typically 50-80% retention
    pct_retained = case_when(
      participation_type == "Held in Full"    ~ 1.00,
      participation_type == "Participated Out"~ round(runif(n(), 0.50, 0.85), 2),
      participation_type == "Participated In" ~ round(runif(n(), 0.10, 0.49), 2)
    ),
    
    # FCE's actual net exposure after participations
    net_exposure = round(outstanding_balance * pct_retained, -2),
    
    # For participated-in loans: which region did it come from?
    originating_region = case_when(
      participation_type == "Participated In"  ~ sample(outside_regions, n(), replace = TRUE),
      participation_type == "Participated Out" ~ "Northeast - FCE Territory",
      TRUE                                     ~ "Northeast - FCE Territory"
    ),
    
    # Lead lender flag — does FCE manage the relationship?
    lead_lender = case_when(
      participation_type == "Held in Full"     ~ TRUE,
      participation_type == "Participated Out" ~ TRUE,   # FCE originated, still leads
      participation_type == "Participated In"  ~ FALSE   # Another bank leads
    )
  )



# ============================================================
# Assign Internal Risk Ratings
# Based on DSCR and credit score — simplified but realistic
# ============================================================

portfolio <- portfolio %>%
  mutate(
    
    # Risk rating 1-7 (1 = best, 7 = worst/default)
    # Mirrors how ag lenders typically grade their book
    risk_rating = case_when(
      dscr >= 1.50 & credit_score >= 720  ~ 1,  # Pass — Strong
      dscr >= 1.25 & credit_score >= 680  ~ 2,  # Pass — Satisfactory
      dscr >= 1.10 & credit_score >= 640  ~ 3,  # Pass — Acceptable
      dscr >= 1.00 & credit_score >= 600  ~ 4,  # Watch
      dscr >= 0.85 & credit_score >= 560  ~ 5,  # Special Mention
      dscr >= 0.70                         ~ 6,  # Substandard
      TRUE                                 ~ 7   # Doubtful/Loss
    ),
    
    # Loan status derived from risk rating
    loan_status = case_when(
      risk_rating <= 3 ~ "Current",
      risk_rating == 4 ~ "Watch",
      risk_rating == 5 ~ "Special Mention",
      risk_rating == 6 ~ "Substandard",
      risk_rating == 7 ~ "Default"
    ),
    
    # Clean up any extreme values
    dscr         = pmax(dscr, 0.10),
    credit_score = pmin(pmax(credit_score, 500), 850)
  )






# ============================================================
# Sanity Check
# ============================================================

# How many loans per segment?
portfolio %>%
  count(segment) %>%
  mutate(pct = percent(n / sum(n))) %>%
  arrange(desc(n))

# What does the portfolio look like financially?
portfolio %>%
  summarise(
    total_loans        = n(),
    total_exposure     = dollar(sum(outstanding_balance)),
    avg_loan_size      = dollar(mean(loan_amount)),
    avg_dscr           = mean(dscr),
    avg_ltv            = mean(ltv),
    avg_credit_score   = mean(credit_score),
    pct_generational   = percent(mean(generational))
  )

# Credit quality distribution
portfolio %>%
  count(loan_status) %>%
  mutate(pct = percent(n / sum(n)))


# Participation Output
portfolio %>%
  group_by(participation_type) %>%
  summarise(
    n_loans            = n(),
    total_gross        = dollar(sum(outstanding_balance)),
    total_net_exposure = dollar(sum(net_exposure)),
    .groups = "drop"
  )




# Convert net_exposure to numeric
portfolio <- portfolio %>%
  mutate(net_exposure = as.numeric(net_exposure))
# True Net Exposure
tibble(
  gross_exposure = dollar(sum(portfolio$outstanding_balance)),
  net_exposure   = dollar(sum(portfolio$net_exposure)),
  difference     = dollar(sum(portfolio$outstanding_balance) - sum(portfolio$net_exposure))
)










### EXPLORATORY DATA ANALYSIS --- THE STORY

# ============================================================
# Step 2: EDA — Portfolio Visualization
# ============================================================

# Custom professional theme for all plots
theme_fce <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.title    = element_text(face = "bold", size = 15, hjust = 0),
      plot.subtitle = element_text(color = "grey40", size = 11, hjust = 0),
      plot.caption  = element_text(color = "grey60", size = 9),
      axis.title    = element_text(face = "bold", size = 11),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "bottom"
    )
}

# FCE color palette — professional greens reflecting agriculture
fce_colors <- c(
  "#2D6A4F", "#40916C", "#52B788", "#74C69D",
  "#95D5B2", "#B7E4C7", "#D8F3DC", "#1B4332"
)






# ============================================================
# Chart 1: Portfolio Exposure by Segment
# ============================================================

segment_summary <- portfolio %>%
  group_by(segment) %>%
  summarise(
    total_exposure = sum(outstanding_balance),
    n_loans        = n(),
    .groups = "drop"
  ) %>%
  mutate(
    pct_exposure = total_exposure / sum(total_exposure),
    segment      = fct_reorder(segment, total_exposure)  # Sort bars by size
  )

ggplot(segment_summary, aes(x = segment, y = total_exposure, fill = segment)) +
  geom_col(show.legend = FALSE, width = 0.7) +
  geom_text(aes(label = paste0(percent(pct_exposure, accuracy = 0.1), "\n",
                               dollar(total_exposure / 1e6, accuracy = 0.1), "M")),
            hjust = -0.1, size = 3.5, fontface = "bold") +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = dollar_format(scale = 1e-6, suffix = "M"),
                     expand = expansion(mult = c(0, 0.25))) +
  scale_fill_manual(values = fce_colors) +
  labs(
    title    = "Portfolio Exposure by Lending Segment",
    subtitle = "Outstanding balance concentration — Dairy is largest single segment",
    x        = NULL,
    y        = "Outstanding Balance ($M)",
    caption  = "Synthetic portfolio for demonstration purposes"
  ) +
  theme_fce()





# ============================================================
# Chart 2: Credit Quality Heatmap by Segment
# ============================================================

quality_heatmap <- portfolio %>%
  group_by(segment, loan_status) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(segment) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  mutate(
    loan_status = factor(loan_status,
                         levels = c("Current", "Watch",
                                    "Special Mention", "Substandard", "Default"))
  )

ggplot(quality_heatmap, aes(x = loan_status, y = segment, fill = pct)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = percent(pct, accuracy = 1)),
            size = 3.5, fontface = "bold",
            color = ifelse(quality_heatmap$pct > 0.4, "white", "black")) +
  scale_fill_gradient(low = "#D8F3DC", high = "#1B4332",
                      labels = percent_format()) +
  labs(
    title    = "Credit Quality Distribution by Segment",
    subtitle = "% of loans in each risk category — darker = higher concentration",
    x        = "Loan Status",
    y        = NULL,
    fill     = "% of Segment"
  ) +
  theme_fce() +
  theme(legend.position = "right")



# ============================================================
# Chart 3: DSCR Distribution with Risk Thresholds
# ============================================================

ggplot(portfolio, aes(x = dscr, fill = loan_status)) +
  geom_histogram(binwidth = 0.10, color = "white", linewidth = 0.3) +
  
  # Key threshold lines
  geom_vline(xintercept = 1.00, color = "red",    linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = 1.20, color = "orange", linetype = "dashed", linewidth = 1) +
  
  # Annotations for thresholds
  annotate("text", x = 1.00, y = Inf, label = "Break-even\n(1.0x)",
           vjust = 2, hjust = 1.1, color = "red", size = 3.5, fontface = "bold") +
  annotate("text", x = 1.20, y = Inf, label = "Minimum\nHealthy (1.2x)",
           vjust = 2, hjust = 1.1, color = "orange", size = 3.5, fontface = "bold") +
  
  scale_fill_manual(values = c("Current"         = "#2D6A4F",
                               "Watch"           = "#95D5B2",
                               "Special Mention" = "#F4A261",
                               "Substandard"     = "#E76F51",
                               "Default"         = "#C1121F")) +
  scale_x_continuous(breaks = seq(0, 3, 0.25)) +
  labs(
    title    = "Debt Service Coverage Ratio (DSCR) Distribution",
    subtitle = "Loans left of the 1.0x line cannot cover debt payments from operating income",
    x        = "DSCR",
    y        = "Number of Loans",
    fill     = "Loan Status",
    caption  = "Red dashed = break-even | Orange dashed = minimum healthy threshold"
  ) +
  theme_fce()



# ============================================================
# Chart 4: Loan Size Distribution by Segment
# ============================================================

portfolio %>%
  mutate(segment = fct_reorder(segment, loan_amount, .fun = median)) %>%
  ggplot(aes(x = segment, y = loan_amount, fill = segment)) +
  geom_boxplot(show.legend = FALSE, outlier.alpha = 0.4, width = 0.6) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(scale = 1e-6, suffix = "M")) +
  scale_fill_manual(values = fce_colors) +
  labs(
    title    = "Loan Size Distribution by Segment",
    subtitle = "Median and spread of original loan amounts — Dairy and Agri-Business are largest",
    x        = NULL,
    y        = "Loan Amount",
    caption  = "Box = 25th–75th percentile | Line = median | Dots = outliers"
  ) +
  theme_fce()




# ============================================================
# Chart 5: Geographic Exposure by State
# ============================================================

state_summary <- portfolio %>%
  group_by(state) %>%
  summarise(
    total_exposure = sum(outstanding_balance),
    n_loans        = n(),
    avg_dscr       = mean(dscr),
    .groups = "drop"
  ) %>%
  mutate(
    pct_exposure = total_exposure / sum(total_exposure),
    state        = fct_reorder(state, total_exposure)
  )

ggplot(state_summary, aes(x = state, y = total_exposure, fill = avg_dscr)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(dollar(total_exposure / 1e6, accuracy = 1), "M\n",
                               "(", n_loans, " loans)")),
            hjust = -0.1, size = 3.2) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = dollar_format(scale = 1e-6, suffix = "M"),
                     expand = expansion(mult = c(0, 0.30))) +
  scale_fill_gradient(low = "#E76F51", high = "#2D6A4F",
                      name = "Avg DSCR",
                      limits = c(1.0, 1.7)) +
  labs(
    title    = "Geographic Exposure by State",
    subtitle = "Total outstanding balance by state — color shows average DSCR health",
    x        = NULL,
    y        = "Outstanding Balance ($M)",
    caption  = "FCE 8-state territory | Green = healthier DSCR | Red = weaker DSCR"
  ) +
  theme_fce()






# ============================================================
# Chart 6: Gross vs. Net Exposure by Participation Type
# ============================================================

portfolio %>%
  group_by(participation_type) %>%
  summarise(
    gross = sum(outstanding_balance),
    net   = sum(net_exposure),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(gross, net),
               names_to  = "exposure_type",
               values_to = "amount") %>%
  mutate(
    participation_type = fct_reorder(participation_type, amount),
    exposure_type      = factor(exposure_type,
                                levels = c("gross", "net"),
                                labels = c("Gross Exposure", "Net Exposure"))
  ) %>%
  ggplot(aes(x = participation_type, y = amount, fill = exposure_type)) +
  geom_col(position = "dodge", width = 0.6) +
  scale_y_continuous(labels = dollar_format(scale = 1e-6, suffix = "M")) +
  scale_fill_manual(values = c("Gross Exposure" = "#95D5B2",
                               "Net Exposure"   = "#2D6A4F")) +
  labs(
    title    = "Gross vs. Net Exposure by Participation Type",
    subtitle = "Participated-In loans show largest gap — risk shared with lead lender",
    x        = NULL,
    y        = "Exposure ($M)",
    fill     = NULL,
    caption  = "Net exposure = FCE's retained share after participations"
  ) +
  theme_fce()








### TABLE AT RISK !!!

# ============================================================
# At-Risk Portfolio Summary Table
# ============================================================

library(gt)

at_risk_summary <- portfolio %>%
  group_by(segment, loan_status) %>%
  summarise(
    n_loans      = n(),
    net_exposure = sum(net_exposure),
    avg_dscr     = mean(dscr),
    .groups = "drop"
  ) %>%
  group_by(segment) %>%
  mutate(
    total_segment_loans    = sum(n_loans),
    total_segment_exposure = sum(net_exposure),
    pct_of_segment         = n_loans / total_segment_loans
  ) %>%
  ungroup() %>%
  # Add a criticized flag — Watch or worse
  mutate(
    is_criticized = loan_status %in% c("Watch", "Special Mention",
                                       "Substandard", "Default")
  ) %>%
  # Reorder loan status
  mutate(
    loan_status = factor(loan_status,
                         levels = c("Current", "Watch",
                                    "Special Mention", "Substandard", "Default"))
  ) %>%
  arrange(segment, loan_status)

# ============================================================
# Segment-Level Risk Scorecard
# ============================================================

risk_scorecard <- portfolio %>%
  group_by(segment) %>%
  summarise(
    total_loans        = n(),
    total_net_exposure = sum(net_exposure),
    avg_dscr           = round(mean(dscr), 2),
    avg_ltv            = round(mean(ltv), 2),
    
    # Count by status
    n_current          = sum(loan_status == "Current"),
    n_watch            = sum(loan_status == "Watch"),
    n_special_mention  = sum(loan_status == "Special Mention"),
    n_substandard      = sum(loan_status == "Substandard"),
    n_default          = sum(loan_status == "Default"),
    
    # Criticized = Watch + Special Mention + Substandard + Default
    n_criticized       = sum(loan_status != "Current"),
    pct_criticized     = round(n_criticized / total_loans, 3),
    
    # At-risk exposure
    criticized_exposure = sum(net_exposure[loan_status != "Current"]),
    pct_exposure_at_risk = round(criticized_exposure / sum(net_exposure), 3),
    
    # DSCR danger zone — below 1.2x
    n_dscr_below_120   = sum(dscr < 1.20),
    n_dscr_below_100   = sum(dscr < 1.00),
    
    .groups = "drop"
  ) %>%
  arrange(desc(pct_criticized))  # Sort worst to best

# ============================================================
# Print as GT Table
# ============================================================

risk_scorecard %>%
  gt() %>%
  tab_header(
    title    = md("**Portfolio Risk Scorecard by Segment**"),
    subtitle = "Ranked by % of criticized loans — Watch, Special Mention, Substandard, Default"
  ) %>%
  
  # Column labels
  cols_label(
    segment              = "Segment",
    total_loans          = "Total Loans",
    total_net_exposure   = "Net Exposure",
    avg_dscr             = "Avg DSCR",
    avg_ltv              = "Avg LTV",
    n_current            = "Current",
    n_watch              = "Watch",
    n_special_mention    = "Spec. Mention",
    n_substandard        = "Substandard",
    n_default            = "Default",
    n_criticized         = "Total Criticized",
    pct_criticized       = "% Criticized",
    criticized_exposure  = "At-Risk Exposure",
    pct_exposure_at_risk = "% Exposure At-Risk",
    n_dscr_below_120     = "DSCR < 1.2x",
    n_dscr_below_100     = "DSCR < 1.0x"
  ) %>%
  
  # Format numbers
  fmt_currency(columns = c(total_net_exposure, criticized_exposure),
               decimals = 0) %>%
  fmt_percent(columns = c(pct_criticized, pct_exposure_at_risk),
              decimals = 1) %>%
  
  # Color the % criticized column — red = bad, green = good
  data_color(
    columns = pct_criticized,
    colors  = scales::col_numeric(
      palette = c("#2D6A4F", "#95D5B2", "#F4A261", "#C1121F"),
      domain  = c(0, 0.6)
    )
  ) %>%
  
  # Color the avg DSCR column
  data_color(
    columns = avg_dscr,
    colors  = scales::col_numeric(
      palette = c("#C1121F", "#F4A261", "#2D6A4F"),
      domain  = c(1.0, 1.7)
    )
  ) %>%
  
  # Highlight the default column
  tab_style(
    style     = cell_fill(color = "#FFF0F0"),
    locations = cells_body(columns = n_default)
  ) %>%
  
  # Add a spanner grouping the risk columns together
  tab_spanner(
    label   = "Loan Count by Status",
    columns = c(n_current, n_watch, n_special_mention, n_substandard, n_default)
  ) %>%
  tab_spanner(
    label   = "DSCR Danger Zone",
    columns = c(n_dscr_below_120, n_dscr_below_100)
  ) %>%
  tab_spanner(
    label   = "Risk Summary",
    columns = c(n_criticized, pct_criticized, criticized_exposure, pct_exposure_at_risk)
  ) %>%
  
  # Footer note
  tab_source_note(
    source_note = "Net exposure used throughout. Criticized = Watch + Special Mention + Substandard + Default."
  ) %>%
  
  # Theme
  tab_options(
    table.font.size         = 13,
    heading.title.font.size = 16,
    column_labels.font.weight = "bold",
    row.striping.include_table_body = TRUE
  )





### Current Expected Credit Loss  --- CECL MODEL BUILDING



# ============================================================
# Step 3: CECL Model
# Step 3A — Probability of Default (PD)
# ============================================================

portfolio <- portfolio %>%
  mutate(
    
    # Base PD from risk rating — anchor point for each grade
    # These rates are calibrated to typical ag lender loss history
    pd_base = case_when(
      risk_rating == 1 ~ 0.0025,   # 0.25% — very strong
      risk_rating == 2 ~ 0.0075,   # 0.75% — satisfactory
      risk_rating == 3 ~ 0.0150,   # 1.50% — acceptable
      risk_rating == 4 ~ 0.0400,   # 4.00% — watch
      risk_rating == 5 ~ 0.1000,   # 10.0% — special mention
      risk_rating == 6 ~ 0.2500,   # 25.0% — substandard
      risk_rating == 7 ~ 0.9000,   # 90.0% — doubtful/loss
      TRUE             ~ 0.0500
    ),
    
    # DSCR adjustment — lower DSCR increases PD
    # Every 0.10 drop below 1.20 adds meaningful default risk
    dscr_adj = case_when(
      dscr >= 1.50 ~ -0.0050,   # Strong coverage — reduce PD
      dscr >= 1.20 ~ 0.0000,    # Healthy — no adjustment
      dscr >= 1.00 ~ 0.0100,    # Thin coverage — increase PD
      dscr >= 0.85 ~ 0.0300,    # Below break-even — significant increase
      TRUE         ~ 0.0500     # Severe — large increase
    ),
    
    # LTV adjustment — higher LTV means less collateral cushion
    ltv_adj = case_when(
      ltv <= 0.50 ~ -0.0025,    # Well secured
      ltv <= 0.65 ~  0.0000,    # Normal
      ltv <= 0.75 ~  0.0050,    # Elevated
      ltv <= 0.85 ~  0.0100,    # High
      TRUE        ~  0.0200     # Very high — limited collateral cushion
    ),
    
    # Generational relationship adjustment
    # Long-term clients have demonstrated resilience through cycles
    relationship_adj = case_when(
      generational == TRUE & years_client >= 30 ~ -0.0050,
      generational == TRUE                      ~ -0.0025,
      TRUE                                      ~  0.0000
    ),
    
    # Final PD — combine base with adjustments, cap between 0.1% and 95%
    pd = pmin(pmax(pd_base + dscr_adj + ltv_adj + relationship_adj, 0.001), 0.95)
  )




# ============================================================
# Step 3B — Loss Given Default (LGD)
# ============================================================

portfolio <- portfolio %>%
  mutate(
    
    # Base LGD from collateral type (segment proxy)
    # Real estate secured ag loans recover more than equipment/receivables
    lgd_base = case_when(
      segment == "Dairy"               ~ 0.25,  # Strong real estate collateral
      segment == "Row Crop"            ~ 0.30,  # Land-secured, good recovery
      segment == "Timber/Forest"       ~ 0.28,  # Timber land holds value
      segment == "Livestock"           ~ 0.40,  # Animal collateral depreciates fast
      segment == "Fishing/Aquaculture" ~ 0.45,  # Vessels/permits — specialized assets
      segment == "Agri-Business"       ~ 0.35,  # Mixed collateral
      segment == "Greenhouse/Nursery"  ~ 0.42,  # Specialized structures
      TRUE                             ~ 0.38
    ),
    
    # LTV adjustment — high LTV means less collateral buffer
    lgd_ltv_adj = case_when(
      ltv <= 0.50 ~ -0.05,   # Well secured — lower loss
      ltv <= 0.65 ~  0.00,   # Normal
      ltv <= 0.75 ~  0.05,   # Elevated LTV
      ltv <= 0.85 ~  0.10,   # High LTV — limited recovery
      TRUE        ~  0.15    # Very high — significant loss expected
    ),
    
    # Final LGD — cap between 5% and 90%
    lgd = pmin(pmax(lgd_base + lgd_ltv_adj, 0.05), 0.90)
  )



# ============================================================
# Step 3C — Expected Credit Loss (ECL)
# ============================================================

portfolio <- portfolio %>%
  mutate(
    
    # Remaining loan term as maturity adjustment
    # Longer remaining life = more time for losses to occur
    remaining_term = pmax(loan_term_years - (2025 - vintage), 1),
    
    # Maturity factor — scales ECL for loan life
    # Longer loans carry more lifetime loss exposure
    maturity_factor = case_when(
      remaining_term <= 2  ~ 0.70,
      remaining_term <= 5  ~ 0.85,
      remaining_term <= 10 ~ 1.00,
      remaining_term <= 20 ~ 1.15,
      TRUE                 ~ 1.25
    ),
    
    # ECL = PD × LGD × EAD × Maturity Factor
    ecl = round(pd * lgd * net_exposure * maturity_factor, 2),
    
    # ECL as % of net exposure — useful for benchmarking
    ecl_rate = round(ecl / net_exposure, 4)
  )








# ============================================================
# Step 3D — CECL Reserve Summary
# ============================================================
cecl_summary <- portfolio %>%
  summarise(
    total_loans        = n(),
    net_exposure       = sum(net_exposure),
    total_ecl          = sum(ecl),
    ecl_rate           = sum(ecl) / sum(net_exposure),
    avg_pd             = mean(pd),
    avg_lgd            = mean(lgd)
  )
# ============================================================
# CECL Portfolio Summary — Visual Card
# ============================================================

cecl_portfolio_card <- tibble(
  metric = c("Net Exposure", "Total ECL Reserve",
             "Reserve Rate", "Avg PD", "Avg LGD"),
  value  = c(dollar(cecl_summary$net_exposure),
             dollar(cecl_summary$total_ecl),
             percent(cecl_summary$ecl_rate, accuracy = 0.01),
             percent(cecl_summary$avg_pd,   accuracy = 0.01),
             percent(cecl_summary$avg_lgd,  accuracy = 0.01)),
  icon   = c("🏦", "⚠️", "📊", "📉", "💰")
) %>%
  gt() %>%
  tab_header(
    title    = md("**CECL Portfolio Summary — Baseline**"),
    subtitle = md("*Expected Credit Loss under current portfolio conditions*")
  ) %>%
  cols_label(
    icon   = "",
    metric = "Metric",
    value  = "Value"
  ) %>%
  cols_align(align = "left",  columns = c(icon, metric)) %>%
  cols_align(align = "right", columns = value) %>%
  cols_width(
    icon   ~ px(40),
    metric ~ px(200),
    value  ~ px(150)
  ) %>%
  # Highlight the two most important rows
  tab_style(
    style     = list(cell_fill(color = "#D8F3DC"),
                     cell_text(weight = "bold")),
    locations = cells_body(rows = metric == "Total ECL Reserve")
  ) %>%
  tab_style(
    style     = list(cell_fill(color = "#D8F3DC"),
                     cell_text(weight = "bold")),
    locations = cells_body(rows = metric == "Reserve Rate")
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold", size = px(14)),
    locations = cells_body(columns = value)
  ) %>%
  tab_source_note(
    source_note = md("*Baseline reserves prior to stress testing. ECL = PD × LGD × EAD × Maturity Factor.*")
  ) %>%
  tab_style(
    style     = cell_text(color = "white", weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  tab_options(
    table.font.size                  = 13,
    heading.title.font.size          = 17,
    heading.subtitle.font.size       = 12,
    row.striping.include_table_body  = TRUE,
    row.striping.background_color    = "#F9F9F9"
  )

cecl_portfolio_card


# ============================================================

# Build segment data
segment_data <- portfolio %>%
  group_by(segment) %>%
  summarise(
    n_loans      = n(),
    net_exposure = sum(net_exposure),
    total_ecl    = sum(ecl),
    ecl_rate     = sum(ecl) / sum(net_exposure),
    avg_pd       = mean(pd),
    avg_lgd      = mean(lgd),
    .groups      = "drop"
  ) %>%
  arrange(desc(ecl_rate))

# Build grand total row
grand_total <- tibble(
  segment      = "TOTAL PORTFOLIO",
  n_loans      = sum(segment_data$n_loans),
  net_exposure = sum(segment_data$net_exposure),
  total_ecl    = sum(segment_data$total_ecl),
  ecl_rate     = sum(segment_data$total_ecl) / sum(segment_data$net_exposure),
  avg_pd       = mean(portfolio$pd),
  avg_lgd      = mean(portfolio$lgd)
)

# Combine
segment_table <- bind_rows(segment_data, grand_total)

# Render gt table
segment_table %>%
  gt() %>%
  tab_header(
    title    = md("**CECL Reserve Requirement by Segment**"),
    subtitle = md("*Expected Credit Loss = PD × LGD × EAD × Maturity Factor | Ranked by Reserve Rate*")
  ) %>%
  cols_label(
    segment      = "Segment",
    n_loans      = "Loans",
    net_exposure = "Net Exposure",
    total_ecl    = "ECL Reserve",
    ecl_rate     = "Reserve Rate",
    avg_pd       = "Avg PD",
    avg_lgd      = "Avg LGD"
  ) %>%
  fmt_currency(columns = c(net_exposure, total_ecl), decimals = 0) %>%
  fmt_percent(columns  = c(ecl_rate, avg_pd, avg_lgd), decimals = 2) %>%
  data_color(
    columns = ecl_rate,
    rows    = segment != "TOTAL PORTFOLIO",
    colors  = scales::col_numeric(
      palette = c("#2D6A4F", "#95D5B2", "#F4A261", "#C1121F"),
      domain  = c(0, 0.15)
    )
  ) %>%
  tab_style(
    style     = list(
      cell_fill(color = "#2D6A4F"),
      cell_text(weight = "bold", color = "white")
    ),
    locations = cells_body(rows = segment == "TOTAL PORTFOLIO")
  ) %>%
  tab_style(
    style     = list(
      cell_fill(color = "#2D6A4F"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_labels()
  ) %>%
  tab_options(
    table.font.size                 = 13,
    heading.title.font.size         = 17,
    heading.subtitle.font.size      = 12,
    row.striping.include_table_body = TRUE,
    row.striping.background_color   = "#F9F9F9"
  ) %>%
  tab_source_note(
    source_note = "Net exposure used throughout. Reserve rate = ECL / Net Exposure."
  )




### STRESS TESTING --- MODEL BUILD 

### 2-SCENARIO MODEL --- TARIFFS & EXTENDED HIGH RATES


# ============================================================
# Step 4: Stress Testing
# Step 4A — Scenario Parameters
# ============================================================

# --- Scenario 1: Tariff Shock ---
# Based on 2025 trade disruption — China/Canada/Mexico ag export impact
tariff_dscr_shock <- c(
  "Dairy"               = -0.20,  # 20% revenue decline
  "Row Crop"            = -0.25,  # 25% — most China-exposed
  "Livestock"           = -0.20,  # 20% — pork/beef export hit
  "Fishing/Aquaculture" = -0.15,  # 15% — moderate export exposure
  "Agri-Business"       = -0.15,  # 15% — indirect, serves farmers
  "Timber/Forest"       = -0.10,  # 10% — less trade exposed
  "Greenhouse/Nursery"  = -0.10,  # 10% — primarily domestic
  "Other Ag"            = -0.12   # 12% — blended exposure
)

tariff_ltv_shock <- c(
  "Dairy"               =  0.05,  # Farmland softens with income
  "Row Crop"            =  0.07,  # Crop land tied to commodity prices
  "Livestock"           =  0.05,
  "Fishing/Aquaculture" =  0.04,
  "Agri-Business"       =  0.03,
  "Timber/Forest"       =  0.02,
  "Greenhouse/Nursery"  =  0.03,
  "Other Ag"            =  0.03
)

# --- Scenario 2: Extended High Rates ---
# Based on Fed holding rates elevated — higher for longer
rate_dscr_shock <- c(
  "Dairy"               = -0.12,  # Variable rate exposure high
  "Row Crop"            = -0.10,
  "Livestock"           = -0.12,
  "Fishing/Aquaculture" = -0.10,
  "Agri-Business"       = -0.08,
  "Timber/Forest"       = -0.08,
  "Greenhouse/Nursery"  = -0.10,
  "Other Ag"            = -0.08
)

rate_ltv_shock <- c(
  "Dairy"               =  0.06,  # Cap rate expansion compresses land values
  "Row Crop"            =  0.06,
  "Livestock"           =  0.05,
  "Fishing/Aquaculture" =  0.04,
  "Agri-Business"       =  0.04,
  "Timber/Forest"       =  0.05,
  "Greenhouse/Nursery"  =  0.04,
  "Other Ag"            =  0.04
)

# --- Scenario 3: Combined Shock ---
# Both scenarios simultaneously — moderated to avoid double counting
# Applied at 85% of additive impact
combined_factor <- 0.85







# ============================================================
# Step 4B — Stress Testing Function
# ============================================================

apply_stress <- function(portfolio, dscr_shocks, ltv_shocks,
                         scenario_name) {
  
  portfolio %>%
    mutate(
      
      # Apply DSCR shock by segment
      dscr_stressed = dscr * (1 + dscr_shocks[segment]),
      dscr_stressed = pmax(dscr_stressed, 0.10),  # Floor at 0.10
      
      # Apply LTV shock by segment
      ltv_stressed  = ltv + ltv_shocks[segment],
      ltv_stressed  = pmin(ltv_stressed, 0.98),   # Cap at 98%
      
      # Re-grade risk rating under stress
      risk_rating_stressed = case_when(
        dscr_stressed >= 1.50 & credit_score >= 720 ~ 1,
        dscr_stressed >= 1.25 & credit_score >= 680 ~ 2,
        dscr_stressed >= 1.10 & credit_score >= 640 ~ 3,
        dscr_stressed >= 1.00 & credit_score >= 600 ~ 4,
        dscr_stressed >= 0.85 & credit_score >= 560 ~ 5,
        dscr_stressed >= 0.70                        ~ 6,
        TRUE                                         ~ 7
      ),
      
      # Stressed loan status
      loan_status_stressed = case_when(
        risk_rating_stressed <= 3 ~ "Current",
        risk_rating_stressed == 4 ~ "Watch",
        risk_rating_stressed == 5 ~ "Special Mention",
        risk_rating_stressed == 6 ~ "Substandard",
        risk_rating_stressed == 7 ~ "Default"
      ),
      
      # Recalculate PD under stress
      pd_stressed_base = case_when(
        risk_rating_stressed == 1 ~ 0.0025,
        risk_rating_stressed == 2 ~ 0.0075,
        risk_rating_stressed == 3 ~ 0.0150,
        risk_rating_stressed == 4 ~ 0.0400,
        risk_rating_stressed == 5 ~ 0.1000,
        risk_rating_stressed == 6 ~ 0.2500,
        risk_rating_stressed == 7 ~ 0.9000,
        TRUE                      ~ 0.0500
      ),
      
      # DSCR adjustment on stressed DSCR
      dscr_adj_stressed = case_when(
        dscr_stressed >= 1.50 ~ -0.0050,
        dscr_stressed >= 1.20 ~  0.0000,
        dscr_stressed >= 1.00 ~  0.0100,
        dscr_stressed >= 0.85 ~  0.0300,
        TRUE                  ~  0.0500
      ),
      
      # LTV adjustment on stressed LTV
      ltv_adj_stressed = case_when(
        ltv_stressed <= 0.50 ~ -0.0025,
        ltv_stressed <= 0.65 ~  0.0000,
        ltv_stressed <= 0.75 ~  0.0050,
        ltv_stressed <= 0.85 ~  0.0100,
        TRUE                 ~  0.0200
      ),
      
      # Final stressed PD
      pd_stressed = pmin(pmax(
        pd_stressed_base + dscr_adj_stressed +
          ltv_adj_stressed + relationship_adj,
        0.001), 0.95),
      
      # Recalculate LGD under stress
      lgd_stressed = pmin(pmax(lgd_base + ltv_adj_stressed + 0.02, 0.05), 0.90),
      
      # Recalculate ECL under stress
      ecl_stressed = round(pd_stressed * lgd_stressed *
                             net_exposure * maturity_factor, 2),
      
      # Tag the scenario
      scenario = scenario_name
    )
}





# ============================================================
# Step 4C — Apply Scenarios
# ============================================================

# Scenario 1 — Tariff Shock
portfolio_tariff <- apply_stress(
  portfolio    = portfolio,
  dscr_shocks  = tariff_dscr_shock,
  ltv_shocks   = tariff_ltv_shock,
  scenario_name = "Tariff Shock"
)

# Scenario 2 — Extended High Rates
portfolio_rates <- apply_stress(
  portfolio    = portfolio,
  dscr_shocks  = rate_dscr_shock,
  ltv_shocks   = rate_ltv_shock,
  scenario_name = "Extended High Rates"
)

# Scenario 3 — Combined (both shocks at 85% intensity)
portfolio_combined <- apply_stress(
  portfolio    = portfolio,
  dscr_shocks  = (tariff_dscr_shock + rate_dscr_shock) * combined_factor,
  ltv_shocks   = (tariff_ltv_shock  + rate_ltv_shock)  * combined_factor,
  scenario_name = "Combined Shock"
)



# ============================================================
# Step 4D — Scenario Comparison Summary
# ============================================================

# Summarize each scenario
summarize_scenario <- function(stressed_portfolio, scenario_name) {
  stressed_portfolio %>%
    summarise(
      scenario          = scenario_name,
      net_exposure      = sum(net_exposure),
      ecl_stressed      = sum(ecl_stressed),
      ecl_rate          = sum(ecl_stressed) / sum(net_exposure),
      avg_pd            = mean(pd_stressed),
      avg_lgd           = mean(lgd_stressed),
      n_default         = sum(loan_status_stressed == "Default"),
      n_criticized      = sum(loan_status_stressed != "Current"),
      pct_criticized    = mean(loan_status_stressed != "Current"),
      .groups           = "drop"
    )
}

# Baseline summary for comparison
baseline_summary <- portfolio %>%
  summarise(
    scenario       = "Baseline",
    net_exposure   = sum(net_exposure),
    ecl_stressed   = sum(ecl),
    ecl_rate       = sum(ecl) / sum(net_exposure),
    avg_pd         = mean(pd),
    avg_lgd        = mean(lgd),
    n_default      = sum(loan_status == "Default"),
    n_criticized   = sum(loan_status != "Current"),
    pct_criticized = mean(loan_status != "Current")
  )

# Combine all scenarios
scenario_comparison <- bind_rows(
  baseline_summary,
  summarize_scenario(portfolio_tariff,   "Tariff Shock"),
  summarize_scenario(portfolio_rates,    "Extended High Rates"),
  summarize_scenario(portfolio_combined, "Combined Shock")
) %>%
  mutate(
    ecl_increase       = ecl_stressed - first(ecl_stressed),
    ecl_increase_pct   = (ecl_stressed - first(ecl_stressed)) / first(ecl_stressed),
    reserve_adequacy   = case_when(
      scenario == "Baseline"            ~ "✅ Baseline",
      ecl_increase_pct <= 0.25          ~ "🟡 Moderate Stress",
      ecl_increase_pct <= 0.60          ~ "🟠 Elevated Stress",
      TRUE                              ~ "🔴 Severe Stress"
    )
  )

# Render as gt table
scenario_comparison %>%
  select(scenario, ecl_stressed, ecl_rate, ecl_increase,
         ecl_increase_pct, avg_pd, n_default,
         n_criticized, pct_criticized, reserve_adequacy) %>%
  gt() %>%
  tab_header(
    title    = md("**Stress Test Results — Scenario Comparison**"),
    subtitle = md("*Impact on CECL reserves under three adverse scenarios*")
  ) %>%
  cols_label(
    scenario         = "Scenario",
    ecl_stressed     = "ECL Reserve",
    ecl_rate         = "Reserve Rate",
    ecl_increase     = "$ Increase vs Baseline",
    ecl_increase_pct = "% Increase",
    avg_pd           = "Avg PD",
    n_default        = "# Defaults",
    n_criticized     = "# Criticized",
    pct_criticized   = "% Criticized",
    reserve_adequacy = "Stress Level"
  ) %>%
  fmt_currency(columns = c(ecl_stressed, ecl_increase), decimals = 0) %>%
  fmt_percent(columns  = c(ecl_rate, ecl_increase_pct,
                           avg_pd, pct_criticized), decimals = 2) %>%
  fmt_number(columns   = c(n_default, n_criticized), decimals = 0) %>%
  
  # Color the ECL increase column
  data_color(
    columns = ecl_increase_pct,
    colors  = scales::col_numeric(
      palette = c("#2D6A4F", "#F4A261", "#C1121F"),
      domain  = c(0, 1.5)
    )
  ) %>%
  
  # Highlight baseline row
  tab_style(
    style     = list(cell_fill(color = "#D8F3DC"),
                     cell_text(weight = "bold")),
    locations = cells_body(rows = scenario == "Baseline")
  ) %>%
  
  # Highlight combined shock row
  tab_style(
    style     = list(cell_fill(color = "#FFE8E8"),
                     cell_text(weight = "bold")),
    locations = cells_body(rows = scenario == "Combined Shock")
  ) %>%
  
  # Column headers
  tab_style(
    style     = list(cell_fill(color = "#2D6A4F"),
                     cell_text(color = "white", weight = "bold")),
    locations = cells_column_labels()
  ) %>%
  # Coloring for Legibility 
  tab_style(
    style     = cell_text(color = "black", weight = "bold"),
    locations = cells_body(columns = ecl_increase_pct)
  ) %>%
  tab_options(
    table.font.size                 = 13,
    heading.title.font.size         = 17,
    heading.subtitle.font.size      = 12,
    row.striping.include_table_body = TRUE,
    row.striping.background_color   = "#F9F9F9"
  ) %>%
  tab_source_note(
    source_note = md("*Tariff shock based on 2025 US trade disruption with China/Canada/Mexico. Rate shock based on Fed funds rate persistence above 5%. Combined scenario applies both at 85% intensity to avoid double-counting.*")
  )






# ============================================================
# Step 4E — Segment Stress Breakdown
# ============================================================

stressed_by_segment <- bind_rows(
  portfolio %>%
    group_by(segment) %>%
    summarise(ecl = sum(ecl), .groups = "drop") %>%
    mutate(scenario = "Baseline"),
  
  portfolio_tariff %>%
    group_by(segment) %>%
    summarise(ecl = sum(ecl_stressed), .groups = "drop") %>%
    mutate(scenario = "Tariff Shock"),
  
  portfolio_rates %>%
    group_by(segment) %>%
    summarise(ecl = sum(ecl_stressed), .groups = "drop") %>%
    mutate(scenario = "Extended High Rates"),
  
  portfolio_combined %>%
    group_by(segment) %>%
    summarise(ecl = sum(ecl_stressed), .groups = "drop") %>%
    mutate(scenario = "Combined Shock")
) %>%
  mutate(
    scenario = factor(scenario,
                      levels = c("Baseline", "Tariff Shock",
                                 "Extended High Rates", "Combined Shock"))
  )

# Visualize
ggplot(stressed_by_segment,
       aes(x = reorder(segment, ecl), y = ecl,
           fill = scenario)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(scale = 1e-6,
                                            suffix = "M",
                                            accuracy = 0.1)) +
  scale_fill_manual(values = c(
    "Baseline"            = "#2D6A4F",
    "Tariff Shock"        = "#F4A261",
    "Extended High Rates" = "#E76F51",
    "Combined Shock"      = "#C1121F"
  )) +
  labs(
    title    = "ECL Reserve by Segment — Baseline vs. Stress Scenarios",
    subtitle = "Combined shock shows maximum reserve requirement by segment",
    x        = NULL,
    y        = "ECL Reserve ($M)",
    fill     = "Scenario",
    caption  = "Tariff shock: 2025 trade disruption | Rate shock: Fed funds persistence above 5%"
  ) +
  theme_fce()





# ============================================================
# Step 4F — Segment Stress Comparison Table
# ============================================================

segment_stress_table <- stressed_by_segment %>%
  pivot_wider(names_from = scenario, values_from = ecl) %>%
  rename(
    ecl_baseline = Baseline,
    ecl_tariff   = `Tariff Shock`,
    ecl_rates    = `Extended High Rates`,
    ecl_combined = `Combined Shock`
  ) %>%
  mutate(
    increase_tariff   = ecl_tariff   - ecl_baseline,
    increase_rates    = ecl_rates    - ecl_baseline,
    increase_combined = ecl_combined - ecl_baseline,
    pct_increase_tariff   = increase_tariff   / ecl_baseline,
    pct_increase_rates    = increase_rates    / ecl_baseline,
    pct_increase_combined = increase_combined / ecl_baseline
  ) %>%
  arrange(desc(ecl_combined))

# Grand total row
segment_stress_totals <- segment_stress_table %>%
  summarise(
    segment               = "TOTAL PORTFOLIO",
    ecl_baseline          = sum(ecl_baseline),
    ecl_tariff            = sum(ecl_tariff),
    ecl_rates             = sum(ecl_rates),
    ecl_combined          = sum(ecl_combined),
    increase_tariff       = sum(increase_tariff),
    increase_rates        = sum(increase_rates),
    increase_combined     = sum(increase_combined),
    pct_increase_tariff   = sum(increase_tariff)   / sum(ecl_baseline),
    pct_increase_rates    = sum(increase_rates)    / sum(ecl_baseline),
    pct_increase_combined = sum(increase_combined) / sum(ecl_baseline)
  )

# Combine
bind_rows(segment_stress_table, segment_stress_totals) %>%
  gt() %>%
  tab_header(
    title    = md("**Segment-Level Stress Test — ECL Reserve Impact**"),
    subtitle = md("*Baseline vs. Tariff Shock, Extended High Rates, and Combined Shock*")
  ) %>%
  cols_label(
    segment               = "Segment",
    ecl_baseline          = "Baseline",
    ecl_tariff            = "Tariff Shock",
    ecl_rates             = "High Rates",
    ecl_combined          = "Combined",
    increase_tariff       = "$ Δ Tariff",
    increase_rates        = "$ Δ Rates",
    increase_combined     = "$ Δ Combined",
    pct_increase_tariff   = "% Δ Tariff",
    pct_increase_rates    = "% Δ Rates",
    pct_increase_combined = "% Δ Combined"
  ) %>%
  fmt_currency(
    columns  = c(ecl_baseline, ecl_tariff, ecl_rates, ecl_combined,
                 increase_tariff, increase_rates, increase_combined),
    decimals = 0
  ) %>%
  fmt_percent(
    columns  = c(pct_increase_tariff, pct_increase_rates, pct_increase_combined),
    decimals = 1
  ) %>%
  
  # Spanner headers to group columns
  tab_spanner(
    label   = "ECL Reserve by Scenario",
    columns = c(ecl_baseline, ecl_tariff, ecl_rates, ecl_combined)
  ) %>%
  tab_spanner(
    label   = "$ Increase vs. Baseline",
    columns = c(increase_tariff, increase_rates, increase_combined)
  ) %>%
  tab_spanner(
    label   = "% Increase vs. Baseline",
    columns = c(pct_increase_tariff, pct_increase_rates, pct_increase_combined)
  ) %>%
  
  # Color the combined % increase column
  data_color(
    columns = pct_increase_combined,
    rows    = segment != "TOTAL PORTFOLIO",
    colors  = scales::col_numeric(
      palette = c("#2D6A4F", "#95D5B2", "#F4A261", "#C1121F"),
      domain  = c(0, 2.5)
    )
  ) %>%
  
  # Black text on % increase combined for readability
  tab_style(
    style     = cell_text(color = "black", weight = "bold"),
    locations = cells_body(columns = pct_increase_combined)
  ) %>%
  
  # Total row styling
  tab_style(
    style     = list(
      cell_fill(color = "#2D6A4F"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_body(rows = segment == "TOTAL PORTFOLIO")
  ) %>%
  
  # Column headers
  tab_style(
    style     = list(
      cell_fill(color = "#2D6A4F"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_labels()
  ) %>%
  
  # Spanner header styling
  tab_style(
    style     = list(
      cell_fill(color = "#40916C"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_spanners()
  ) %>%
  
  tab_options(
    table.font.size                 = 12,
    heading.title.font.size         = 17,
    heading.subtitle.font.size      = 12,
    row.striping.include_table_body = TRUE,
    row.striping.background_color   = "#F9F9F9"
  ) %>%
  tab_source_note(
    source_note = md("*Δ = Change vs. Baseline. Tariff Shock: 2025 US trade disruption. Rate Shock: Fed funds persistence above 5%. Combined: Scenarios at 85% intensity.*")
  )





# ============================================================
# Step 4G — Stress Test Headline Summary Card
# ============================================================

tibble(
  scenario    = c("Baseline CECL Reserve",
                  "Tariff Shock",
                  "Extended High Rates",
                  "Combined Shock"),
  ecl_reserve = c(8136864, 16404762, 10461923, 19756586),
  vs_baseline = c(0, 8267898, 2325059, 11619722),
  pct_change  = c(0, 1.0161, 0.2857, 1.4280),
  stress_level = c("✅ Current Position",
                   "🔴 Severe Stress",
                   "🟠 Elevated Stress",
                   "🔴 Severe Stress"),
  narrative   = c(
    "Expected loss under current portfolio conditions",
    "2025 China/Canada/Mexico trade disruption — grain & dairy exports",
    "Fed funds rate persistence above 5% — debt service pressure",
    "Both scenarios combined at 85% intensity — capital planning buffer"
  )
) %>%
  gt() %>%
  tab_header(
    title    = md("**Stress Test Executive Summary**"),
    subtitle = md("*Reserve adequacy under adverse macroeconomic scenarios — FCE Agri-Business Portfolio*")
  ) %>%
  cols_label(
    scenario     = "Scenario",
    ecl_reserve  = "ECL Reserve",
    vs_baseline  = "$ vs. Baseline",
    pct_change   = "% Change",
    stress_level = "Stress Level",
    narrative    = "Key Driver"
  ) %>%
  fmt_currency(columns = c(ecl_reserve, vs_baseline), decimals = 0) %>%
  fmt_percent(columns  = pct_change, decimals = 1) %>%
  
  # Baseline row
  tab_style(
    style     = list(cell_fill(color = "#D8F3DC"),
                     cell_text(weight = "bold")),
    locations = cells_body(rows = scenario == "Baseline CECL Reserve")
  ) %>%
  
  # Combined shock row
  tab_style(
    style     = list(cell_fill(color = "#FFE8E8"),
                     cell_text(weight = "bold")),
    locations = cells_body(rows = scenario == "Combined Shock")
  ) %>%
  
  # Black text on % change for readability
  tab_style(
    style     = cell_text(color = "black", weight = "bold"),
    locations = cells_body(columns = pct_change)
  ) %>%
  
  # Color the % change column
  data_color(
    columns = pct_change,
    colors  = scales::col_numeric(
      palette = c("#2D6A4F", "#F4A261", "#C1121F"),
      domain  = c(0, 1.5)
    )
  ) %>%
  
  # Bold ECL reserve column
  tab_style(
    style     = cell_text(weight = "bold", size = px(13)),
    locations = cells_body(columns = ecl_reserve)
  ) %>%
  
  # Column headers
  tab_style(
    style     = list(
      cell_fill(color = "#2D6A4F"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_labels()
  ) %>%
  cols_width(
    scenario     ~ px(160),
    ecl_reserve  ~ px(120),
    vs_baseline  ~ px(130),
    pct_change   ~ px(90),
    stress_level ~ px(130),
    narrative    ~ px(280)
  ) %>%
  tab_options(
    table.font.size                 = 12,
    heading.title.font.size         = 17,
    heading.subtitle.font.size      = 12,
    row.striping.include_table_body = TRUE,
    row.striping.background_color   = "#F9F9F9"
  ) %>%
  tab_source_note(
    source_note = md("*Combined scenario applies tariff and rate shocks simultaneously at 85% intensity to avoid double-counting. All figures based on net exposure of $351,671,300.*")
  )

