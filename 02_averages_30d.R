# ============================================================
# 02_averages_30d.R
# UK Vote Intention — Polling Average (Last 30 Days)
# ============================================================
# Calculates four averaging methods using only polls from
# the last 30 days, then produces the main Part 1 chart.
# ============================================================
library(tidyverse)
library(readr)
library(ggplot2)
library(forcats)
library(here)
library(ggplot2)


polls_raw <- read_csv(here("output", "polls_2026_clean_30.csv"))

today     <- Sys.Date()
cutoff_30 <- today - 30


# Filter to last 30 days
# GB only, no MRP polls, no future dates, within 30-day window

polls_30d <- polls_raw %>%
  filter(Area == "GB") %>%
  filter(MRP == "No") %>%
  filter(!is.na(end_date)) %>%
  filter(end_date <= today) %>%
  filter(end_date >= cutoff_30) %>%
  arrange(desc(end_date))

cat(sprintf("Polls in last 30 days: %d\n", nrow(polls_30d)))
cat(sprintf("Pollsters: %d\n", n_distinct(polls_30d$org)))
cat(sprintf("Date range: %s to %s\n\n",
            min(polls_30d$end_date),
            max(polls_30d$end_date)))

cat("Polls included:\n")
polls_30d %>%
  select(end_date, org, N) %>%
  print(n = Inf)
cat("\n")

# Party setup 

party_cols  <- c("Ref", "Lab", "Con", "LD", "Grn", "SNP", "PC")
party_names <- c("Reform", "Labour", "Conservative",
                 "Lib Dem", "Green", "SNP", "Plaid Cymru")

party_colours <- c(
  "Reform"       = "#12B6CF",
  "Labour"       = "#E4003B",
  "Conservative" = "#0087DC",
  "LibDem"      =  "#FAA61A",
  "Green"        = "#02A95B",
  "SNP"          = "#FDF38E",
  "PC"         =   "#3F8428"
)



## weighted mean that handles NAs in either the values or weights.
# Returns NA if no valid observations exist, rather than erroring or returning
# a silently incorrect result.

weighted_avg <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  if (sum(valid) == 0) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}

##Calculate weights ##

## weights are computed for each poll and stored as new columns:
  #   recency_weight  — exponential decay by days since fieldwork end date,
  #                     using lambda = 0.04 (a poll ~17 days old gets ~half
  #                     the weight of one conducted today)
  #   n_weight        — raw sample size, capped at the 90th percentile to
  #                     prevent a single very large poll from dominating
  #   combined_weight — product of the two above; used as the headline method



lambda <- 0.04
n_cap  <- quantile(polls_30d$N, 0.90, na.rm = TRUE)
cat(sprintf("Sample size cap (90th percentile): %d\n\n", round(n_cap)))

polls_30d <- polls_30d %>%
  mutate(
    days_ago        = as.numeric(today - end_date),
    recency_weight  = exp(-lambda * days_ago),
    n_weight        = pmin(N, n_cap),
    combined_weight = recency_weight * n_weight
  )


# ============================================================
## FOUR AVERAGING METHODS
# ============================================================



## Computes all four averages in a single results tibble — one row per method,
# one column per party. Each cell is the relevant weighted (or unweighted) mean
# of that party's vote share across all polls in the 30-day window:
#   Simple mean          — equal weight to every poll
#   Recency weighted     — more recent polls weighted more heavily
#   Sample-size weighted — larger sample polls weighted more heavily (capped)
#   Combined (main)      — product of recency and sample-size weights

cat("-------------------------------------------------------\n")
cat("Averaging methods compared (last 30 days)\n")
cat("-------------------------------------------------------\n\n")

results <- tibble(
  method = c("Simple mean",
             "Recency weighted",
             "Sample-size weighted",
             "Combined (main)"),

  Reform = c(
    round(mean(polls_30d$Ref, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$Ref, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$Ref, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$Ref, polls_30d$combined_weight), 1)
  ),
  Labour = c(
    round(mean(polls_30d$Lab, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$Lab, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$Lab, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$Lab, polls_30d$combined_weight), 1)
  ),
  Conservative = c(
    round(mean(polls_30d$Con, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$Con, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$Con, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$Con, polls_30d$combined_weight), 1)
  ),
  LibDem = c(
    round(mean(polls_30d$LD, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$LD, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$LD, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$LD, polls_30d$combined_weight), 1)
  ),
  Green = c(
    round(mean(polls_30d$Grn, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$Grn, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$Grn, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$Grn, polls_30d$combined_weight), 1)
  ),
  SNP = c(
    round(mean(polls_30d$SNP, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$SNP, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$SNP, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$SNP, polls_30d$combined_weight), 1)
  ),
  PC = c(
    round(mean(polls_30d$PC, na.rm = TRUE), 1),
    round(weighted_avg(polls_30d$PC, polls_30d$recency_weight), 1),
    round(weighted_avg(polls_30d$PC, polls_30d$n_weight), 1),
    round(weighted_avg(polls_30d$PC, polls_30d$combined_weight), 1)
  )
)

print(results)
cat("\n")

write_csv(results, here("output", "polling_averages_30d.csv"))




      four_methods_polls <- results

ft_results <- four_methods_polls %>%
  mutate(method = str_remove(method, " \\(main\\)")) %>%
  flextable() %>%
  set_header_labels(
    method = "Method",
    Ref    = "Reform",
    Lab    = "Labour",
    Con    = "Conservative",
    LD     = "LibDem",
    Grn    = "Green",
    SNP    = "SNP",
    PC     = "Plaid Cymru"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 9, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "method", align = "left", part = "body") %>%
  bold(i = ~ method == "Combined", part = "body") %>%
  width(j = "method", width = 1.6) %>%
  width(j = c("Reform", "Labour", "Conservative", "LibDem", "Green", "SNP", "PC"),
        width = 0.75) %>%
  autofit()

doc <- read_docx() %>%
  body_add_par("Table 2: Polling Averages by Method — Last 30 Days (2026)",
               style = "heading 2") %>%
  body_add_flextable(ft_results)

print(doc, target = here("output", "table_four_methods.docx"))
cat("Saved: output/table_four_methods.docx\n")





# ============================================================
# SECTION 2: MAIN RESULT — COMBINED WEIGHTED AVERAGE
# ============================================================


# Extracts the combined weighted average row from the results table and pivots
# it to long format (one row per party) for use in the chart below.
# Computes approximate 95% confidence intervals around the combined
# weighted average using a weighted standard error formula:
#   SE = sqrt( sum(w_norm * (x - mean)^2) / n )
# where w_norm are the normalised weights. This characterises spread across
# pollsters rather than sampling uncertainty within any single poll.


main_avg <- results %>%
  filter(method == "Combined (main)") %>%
  select(-method) %>%
  pivot_longer(everything(),
               names_to  = "party",
               values_to = "share") %>%
  arrange(desc(share))

print(main_avg)
cat("\n")




## CI 

# --- Uncertainty for combined weighted average ----------------

parties <- c("Ref", "Lab", "Con", "LD", "Grn", "SNP", "PC")

weighted_mean_se <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  x <- x[valid]; w <- w[valid]
  if (length(x) == 0) return(c(mean = NA, se = NA))
  m <- sum(w * x) / sum(w)
  w_norm <- w / sum(w)
  v <- sum(w_norm * (x - m)^2)
  se <- sqrt(v / length(x))
  c(mean = m, se = se)
}

ci_tbl <- map_dfr(
  parties,
  ~{
    stats <- weighted_mean_se(polls_30d[[.x]], polls_30d$combined_weight)
    tibble(
      party = .x,
      mean  = round(stats["mean"], 1),
      se    = stats["se"],
      lower = round(stats["mean"] - 1.96 * stats["se"], 1),
      upper = round(stats["mean"] + 1.96 * stats["se"], 1)
    )
  }
)

write_csv(ci_tbl, here("output", "polling_averages_30d_with_ci.csv"))
ci_tbl


ci_plot <- ci_tbl %>%
  mutate(party = factor(party, levels = parties)) %>%
  ggplot(aes(x = party, y = mean)) +
  geom_col(fill = "grey75") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  labs(
    title = "Combined weighted average with 95% CIs",
    y = "Vote intention (%)", x = NULL
  ) +
  theme_minimal()

ggsave(here("output", "fig_polling_average_30d_ci.png"),
       plot = ci_plot, width = 8, height = 4, dpi = 300)




# ============================================================
# SECTION 3: VISUALISATION
# ============================================================

cat("-------------------------------------------------------\n")
cat("Building chart...\n")
cat("-------------------------------------------------------\n\n")

# Per-pollster min/max for range bars
pollster_range <- polls_30d %>%
  group_by(org) %>%
  slice(1) %>%
  ungroup() %>%
  summarise(
    Ref_min = min(Ref, na.rm = TRUE), Ref_max = max(Ref, na.rm = TRUE),
    Lab_min = min(Lab, na.rm = TRUE), Lab_max = max(Lab, na.rm = TRUE),
    Con_min = min(Con, na.rm = TRUE), Con_max = max(Con, na.rm = TRUE),
    LD_min  = min(LD,  na.rm = TRUE), LD_max  = max(LD,  na.rm = TRUE),
    Grn_min = min(Grn, na.rm = TRUE), Grn_max = max(Grn, na.rm = TRUE),
    SNP_min = min(SNP, na.rm = TRUE), SNP_max = max(SNP, na.rm = TRUE),
    PC_min  = min(PC,  na.rm = TRUE), PC_max  = max(PC,  na.rm = TRUE)
  ) %>%
  pivot_longer(everything(),
               names_to  = c("party_col", ".value"),
               names_sep = "_(?=[^_]+$)")

# Build plot dataframe
plot_data <- main_avg %>%
  mutate(
    party_col = case_when(
      party == "Reform"       ~ "Ref",
      party == "Labour"       ~ "Lab",
      party == "Conservative" ~ "Con",
      party == "LibDem"      ~ "LD",
      party == "Green"        ~ "Grn",
      party == "SNP"          ~ "SNP",
      party == "PC"  ~ "PC"
    )
  ) %>%
  left_join(pollster_range, by = "party_col") %>%
  mutate(party = fct_reorder(party, share, .desc = TRUE))

p1 <- ggplot(plot_data,
             aes(x = share, y = party, colour = party)) +

  # Range bar — min to max across pollsters
  geom_segment(aes(x = min, xend = max,
                   y = party, yend = party),
               linewidth = 3, alpha = 0.2) +

  # Combined weighted average point
  geom_point(size = 5) +

  # Value label
  geom_text(aes(label = paste0(share, "%")),
            hjust = -0.4, size = 3.8,
            fontface = "bold", show.legend = FALSE) +

  scale_colour_manual(values = party_colours) +
  scale_x_continuous(limits = c(0, 40),
                     breaks = seq(0, 40, 5),
                     labels = function(x) paste0(x, "%")) +
  labs(
    title    = "UK Vote Intention — Polling Average",
    subtitle = paste0(
      "Combined recency + sample-size weighted average | ",
      "Last 30 days | n = ", nrow(polls_30d), " polls | ",
      format(today, "%d %B %Y")),
    x       = "Vote share (%)",
    y       = NULL,
    caption = paste0(
      "Bars show range across individual pollsters.\n",
      "MRP polls excluded. GB-only polls.\n",
      "Source: Wikipedia — Opinion polling for the ",
      "next UK general election")
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 16),
    plot.subtitle      = element_text(colour = "grey40", size = 10),
    plot.caption       = element_text(colour = "grey50", size = 8),
    legend.position    = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    axis.text.y        = element_text(face = "bold", size = 11),
    plot.margin        = margin(15, 30, 15, 15)
  )

ggsave(here("output", "fig1_polling_average_30d.png"),
       plot = p1, width = 10, height = 6, dpi = 300)
cat("Saved: output/fig1_polling_average_30d.png\n\n")


