# ============================================================
# 04_clustering.R
# Panel Overlap Detection — Part 2
# ============================================================
# Uses the most recent 30 days of 2026 polling data to:
#   1. Build a pollster x party matrix
#   2. Calculate correlation matrix between pollsters
#   3. Run hierarchical clustering — dendrogram
#   4. Cut tree into clusters and save assignments
#   5. Produce correlation heatmap
# ============================================================

library(tidyverse)
library(here)
library(ggplot2)
library(ggrepel)     
library(pheatmap)
library(RColorBrewer)
library(flextable)

# Install if needed:
# install.packages("ggrepel")

# ============================================================
# SECTION 0: Define Functions
# ============================================================


# poll_avg() computes the combined recency-and-sample-size
# weighted average for a given set of polls as of a specific
# date. 
# weighted_avg() is the same NA-safe helper used in scripts
# 02 and 03 — repeated here to keep the script self-contained.

poll_avg <- function(polls, date, party_cols = c("Lab","LD", "Ref", "Grn", "SNP", "PC", "Others", "Con"),
                     boot_wts = NULL, window = 30, lambda=.04, n_cap_qtl = .9, ...){
  n_cap  <- quantile(polls$N, 0.90, na.rm = TRUE)
  
  polls <- polls %>%
    mutate(
      days_ago        = as.numeric(as.Date(date) - end_date)) %>%
    filter(days_ago > 0 & days_ago < window) 
  if(is.null(boot_wts)){
    polls <- polls %>% mutate(
      recency_weight  = exp(-lambda * days_ago),
      n_weight        = pmin(N, n_cap),
      combined_weight = recency_weight * n_weight
    )
  }else{
    polls <- polls %>% 
      left_join(boot_wts, by="org") %>% 
      mutate(
        recency_weight  = exp(-lambda * days_ago),
        n_weight        = pmin(N, n_cap),
        combined_weight = recency_weight * n_weight * boot_w
      )
  }
  polls %>% 
    summarise(across(all_of(party_cols), ~weighted_avg(.x, combined_weight)))
}

weighted_avg <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  if (sum(valid) == 0) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}



# ============================================================
# SECTION 1: BUILD POLLSTER x PARTY MATRIX
# ============================================================
# For clustering we use all data from the previous election 
# need to calculate the 30-day poll average for every 
# day in the data and then convert the averages and the poll 
# shares to the log-odds scale, then residualize.  Cluster
# the correlation of the average house residuals. 
# Pollsters with fewer than 2 polls are flagged but kept.

polls <- read_csv(here("output", "british_polls_1997_2026.csv"))



party_cols <- c("Lab", "Con", "LD", "Grn", "SNP", "PC", "Ref")

polls26 <- polls %>% 
  filter(end_date > ymd("2024-07-04") & Area == "GB") %>% 
  select(-c("UKIP", "Brx")) %>% 
  filter(!is.na(PC)) %>% 
  mutate(obs = row_number()) 

polls_2026_clean_30d <- polls26 %>% filter(end_date > ymd("2026-03-05") - 30)
#  Calculate weights ##


party_cols <- c("Lab", "Con", "LD", "Grn", "SNP", "PC", "Ref", "Others")

lambda <- 0.15
n_cap <- quantile(polls_2026_clean_30d$N, 0.90, na.rm = TRUE)
cat(sprintf("Sample size cap (90th percentile): %d\n\n", round(n_cap)))

# COMPUTE LOGIT RESIDUALS
# For each poll, compute the 30-day weighted consensus of all other polls as
# of that poll's end date, then express both the poll and the consensus on the
# logit scale relative to Conservative as the reference category. The residual
# is the difference between the two logits: it captures each poll's systematic
# departure from the prevailing consensus, stripped of the common political
# signal that all pollsters are measuring.
#
# Key steps:
#   1. rowwise() + poll_avg() — for each poll, compute the weighted consensus
#      across all polls in the 30-day window ending on that poll's end date
#   2. unnest_wider() — expands the returned tibble into ave_Lab, ave_Con etc.
#   3. Filter rows where the consensus Reform estimate is zero (degenerate)
#   4. Floor shares at 0.1% before logit to avoid log(0) for small parties
#   5. Convert poll shares and consensus shares to logits relative to Con
#   6. Subtract consensus logit from poll logit to get the residual
#
# Pollsters with consistently similar residuals across parties are candidates
# for shared panel resources, since a shared pool would produce correlated
# biases conditional on the true state of opinion.




#  Make Residuals for Clustering ##
polls26r <- polls26 %>%
  rowwise() %>% 
  mutate(ave = poll_avg(polls26, end_date)) %>%
  unnest_wider(ave, names_sep="_") %>% 
  filter(ave_Ref != 0) %>% 
  ## add some positive probability for those that are zero to make the logit defined
  mutate(across(Lab:Ref, ~ifelse(.x < .1, .1, .x))) %>% 
  ## calculate the logits relative to conservative (reference category is arbitrary)
  mutate(across(Lab:Ref, ~log((.x/100)/(Con/100))), 
         ## calculate logits for the predictions relative to conservatives
         across(starts_with("ave_"), ~log((.x/100)/(ave_Con/100)))) %>% 
  ## Calculate residuals - residuals show how different each poll is from the consensus. 
  ## presumably pollsters with similar panels will have similar residuals, while pollsters 
  ## with independent panels will have more unique residuals.
  mutate(across(Lab:Ref, ~.x - get(paste0("ave_", cur_column())))) %>%
  ## keep variables for subsequent analysis
  select(obs, org, end_date, N, Lab:Ref)


# Calculat ethe average pollster residual for each party
# AGGREGATE TO MEAN RESIDUAL PER POLLSTER
# Average each pollster's residuals across all their polls to produce a single
# bias vector per house. This is the quantity that gets clustered — it
# represents each pollster's typical directional departure from the consensus
# rather than noise from any individual poll.
# The org_n label appends the poll count for use in chart axis labels.


res <- polls26r %>% group_by(org) %>% 
  summarise(n = n(), 
            across(Lab:Ref, mean)) %>% 
  mutate(org_n = sprintf("%s (n=%d)", org, n), .before="n") %>% 
  arrange(desc(n))

cat("Pollster matrix (average shares):\n")
print(res %>% select(-org_n))
cat("\n")

# turn into a matrix of pollsters by parties and 
# set rownames to pollster names
res_mat <- res %>% select(Lab, LD:Ref) %>% as.matrix()
rownames(res_mat) <- res$org_n

# Pollsters with only 1 poll — note these
single_poll <- res %>% filter(n == 1)
if (nrow(single_poll) > 0) {
  cat(sprintf(
    "NOTE: %d pollster(s) have only 1 poll in window: %s\n",
    nrow(single_poll),
    paste(single_poll$org, collapse = ", ")
  ))
  cat("These will be included but clustering results may be less stable.\n\n")
}

# ============================================================
# SECTION 2: CORRELATION MATRIX
# ============================================================
# Calculate Pearson correlation between every pair of
# pollsters across their party residualized logits.
# High correlation = similar results = possible panel overlap.
# Transpose the matrix so pollsters are columns,
# then correlate columns.

# Calculate correlation matrix of pollsters 
# based on their average residuals
cor_matrix <- cor(t(res_mat))

cat("Correlation matrix (residuals):\n")
print(round(cor_matrix, 2))
cat("\n")



# ============================================================
# SECTION 3: HIERARCHICAL CLUSTERING — DENDROGRAM
# ============================================================
# Uses the average linkage method which minimises average of 
# all pairwise distances between points in the two clusters - 
# produces a compromise between long chains and very tight clusters.
# Cut the tree at k=4 clusters.


# The distance metric is (1 - correlation), so perfectly
# correlated pollsters have distance 0 and perfectly
# anti-correlated pollsters have distance 2. This maps the
# similarity matrix directly into a dissimilarity space
# suitable for hclust()

cor_dist <- as.dist(1-cor_matrix)

h <- hclust(cor_dist, method = "average") 

# Display in plot pane
par(mar = c(6, 4, 4, 2))
plot(h,
     main = "Pollster Clustering — Dendrogram",
     sub  = paste0("Average method | Polls Since 2024 General Election | k=4 clusters"),
     xlab = "",
     ylab = "Distance (logit residuals)",
     cex  = 0.9,
     cex.main = 1.2)
rect.hclust(h, k = 4, border = brewer.pal(4, "Set1"))

# Save to file
png(here("output", "fig_dendrogram.png"), width = 2400, height = 1600, res = 200)
par(mar = c(6, 4, 4, 2))
plot(h,
     main = "Pollster Clustering — Dendrogram",
     sub  = paste0("Average method | Polls Since 2024 General Election | k=4 clusters"),
     xlab = "",
     ylab = "Distance (logit residuals)",
     cex  = 0.9,
     cex.main = 1.2)
rect.hclust(h, k = 4, border = brewer.pal(4, "Set1"))
dev.off()
cat("Saved: output/fig_dendrogram.png\n\n")



# ============================================================
# SECTION 4: ASSIGN CLUSTER MEMBERSHIP
# ============================================================

cluster_assignments <- as_tibble(cutree(h, k=4), rownames = "org") %>% 
  setNames(c("org", "cluster")) %>% 
  arrange(cluster, org)

cat("Final cluster assignments (k=4):\n")
print(cluster_assignments)
cat("\n")

write_csv(cluster_assignments,
          here("output", "cluster_assignments.csv"))
cat("Saved: output/cluster_assignments.csv\n\n")

ft_clusters <- cluster_assignments %>% 
  flextable() %>%
  set_header_labels(
    org     = "Organisation",
    cluster = "Cluster"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 9, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "org", align = "left", part = "body") %>%
  width(j = "org",     width = 2.0) %>%
  width(j = "cluster", width = 1.0)

doc <- read_docx() %>%
  body_add_par("Table X: Pollster Cluster Assignments",
               style = "heading 2") %>%
  body_add_flextable(ft_clusters)

print(doc, target = here("output", "table_cluster_assignments.docx"))
cat("Saved: output/table_cluster_assignments.docx\n")





cluster_summary_tbl <- cluster_assignments %>%
  arrange(cluster, org) %>%
  group_by(cluster) %>%
  summarise(
    Members = paste(org, collapse = ", "),
    n = n(),
    .groups = "drop"
  ) %>%
  rename(Cluster = cluster, `No. of Pollsters` = n)

ft_clusters <- cluster_summary_tbl %>%
  flextable() %>%
  set_header_labels(
    Cluster            = "Cluster",
    Members            = "Polling Houses",
    `No. of Pollsters` = "N"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 9, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "Members", align = "left", part = "body") %>%
  width(j = "Cluster",            width = 0.7) %>%
  width(j = "Members",            width = 4.0) %>%
  width(j = "No. of Pollsters",   width = 0.6) %>%
  set_formatter(Cluster = function(x) paste0("Cluster ", x))

doc <- read_docx() %>%
  body_add_par("Table X: Pollster Cluster Assignments",
               style = "heading 2") %>%
  body_add_flextable(ft_clusters)

print(doc, target = here("output", "table_cluster_assignments.docx"))
cat("Saved: output/table_cluster_assignments.docx\n")


# ============================================================
# SECTION 5: CORRELATION HEATMAP
# ============================================================

##Builds a 4x4 grid of tile plots where each panel shows the
# pairwise correlations between pollsters from one cluster
# (rows) and another cluster (columns). The diagonal panels
# (r11, r22, r33, r44) show within-cluster correlations;
# the off-diagonal panels show cross-cluster correlations.






hplot_data <- cor_matrix %>% round(2) %>% 
  as.data.frame() %>% 
  rownames_to_column("Pollster") %>% 
  pivot_longer(-Pollster, names_to = "Pollster2", values_to = "Correlation") %>% 
  left_join(cluster_assignments, by = c("Pollster" = "org")) %>%
  left_join(cluster_assignments %>% rename(cluster2=cluster), by = c("Pollster2" = "org"))

plot_label_row <- function(.data){
  ggplot(.data, aes(x = Pollster2, y = Pollster, fill = Correlation)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#4575b4", mid = "white", high = "#d73027", midpoint = 0,
                       limits = c(-1, 1), name = "Correlation") +
  theme_minimal() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(), 
        axis.ticks.x = element_blank(), 
        axis.text.x = element_blank())
}
plot_no_labels <- function(.data){
  ggplot(.data, aes(x = Pollster2, y = Pollster, fill = Correlation)) +
  geom_tile(color = "white", show.legend=FALSE) +
  scale_fill_gradient2(low = "#4575b4", mid = "white", high = "#d73027", midpoint = 0,
                       limits = c(-1, 1), name = "Correlation") +
  theme_minimal() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(), 
        axis.ticks.x = element_blank(), 
        axis.text.x = element_blank(), 
        axis.ticks.y = element_blank(), 
        axis.text.y = element_blank())
  
}

r11 <- hplot_data %>% filter(cluster == 1 & cluster2 == 1) %>% 
  plot_label_row()

r12 <- hplot_data %>% filter(cluster == 1 & cluster2 == 2) %>% 
  plot_no_labels()

r21 <- hplot_data %>% filter(cluster == 2 & cluster2 == 1) %>% 
  plot_label_row()

r13 <- hplot_data %>% filter(cluster == 1 & cluster2 == 3) %>% 
  plot_no_labels()

r31 <- hplot_data %>% filter(cluster == 3 & cluster2 == 1) %>% 
  plot_label_row()

r14 <- hplot_data %>% filter(cluster == 1 & cluster2 == 4) %>% 
  plot_no_labels()

r41 <- hplot_data %>% filter(cluster == 4 & cluster2 == 1) %>% 
  plot_label_row()

r14 <- hplot_data %>% filter(cluster == 1 & cluster2 == 4) %>% 
  plot_no_labels()


r22 <- hplot_data %>% filter(cluster == 2 & cluster2 == 2) %>% 
  plot_no_labels()

r23 <- hplot_data %>% filter(cluster == 2 & cluster2 == 3) %>% 
  plot_no_labels()

r24 <- hplot_data %>% filter(cluster == 2 & cluster2 == 4) %>% 
  plot_no_labels()

r42 <- hplot_data %>% filter(cluster == 4 & cluster2 == 2) %>% 
  plot_no_labels()


r32 <- hplot_data %>% filter(cluster == 3 & cluster2 == 2) %>% 
  plot_no_labels()

r33 <- hplot_data %>% filter(cluster == 3 & cluster2 == 3) %>% 
  plot_no_labels()

r34 <- hplot_data %>% filter(cluster == 3 & cluster2 == 4) %>% 
  plot_no_labels()

r43 <- hplot_data %>% filter(cluster == 4 & cluster2 == 3) %>% 
  plot_no_labels()

r44 <- hplot_data %>% filter(cluster == 4 & cluster2 == 4) %>% 
  plot_no_labels()

library(patchwork)

png(
  filename = here("output", "fig_pheatmap.png"),
  width = 2400, height = 2400, res = 300, bg = "white"
)

((r11 + ggtitle("Pollster Similarity in Logit Residuals, 2026")) + r12 + r13 + r14 + r21 + r22 + r23 + r24 + r31 + r32 + r33 + r34 + r41 + r42 + r43 + r44) +
  plot_layout(guides = "collect", ncol=4, nrow=4, byrow=TRUE, widths = table(cluster_assignments$cluster), heights = table(cluster_assignments$cluster))
dev.off()
cat("Saved: output/fig_correlation_heatmap.png\n\n")




# Build the plot object
p_heatmap <- ((r11 + ggtitle("Pollster Similarity in Logit Residuals, 2026")) + r12 + r13 + r14 +
                r21 + r22 + r23 + r24 +
                r31 + r32 + r33 + r34 +
                r41 + r42 + r43 + r44) +
  plot_layout(guides = "collect", ncol = 4, nrow = 4, byrow = TRUE,
              widths = table(cluster_assignments$cluster),
              heights = table(cluster_assignments$cluster))


print(p_heatmap)

# Save to file
png(filename = here("output", "fig_pheatmap.png"), width = 2400, height = 2400, res = 300, bg = "white")
print(p_heatmap)
dev.off()
cat("Saved: output/fig_correlation_heatmap.png\n\n")

# Build the plot object
p_heatmap <- ((r11 + ggtitle("Pollster Similarity in Logit Residuals, 2026")) + r12 + r13 + r14 +
                r21 + r22 + r23 + r24 +
                r31 + r32 + r33 + r34 +
                r41 + r42 + r43 + r44) +
  plot_layout(guides = "collect", ncol = 4, nrow = 4, byrow = TRUE,
              widths = table(cluster_assignments$cluster),
              heights = table(cluster_assignments$cluster))

# Display in plot pane
print(p_heatmap)

# Save to file
png(filename = here("output", "fig_pheatmap.png"), width = 2400, height = 2400, res = 300, bg = "white")
print(p_heatmap)
dev.off()
cat("Saved: output/fig_correlation_heatmap.png\n\n")





# ============================================================
# SECTION 7: SUMMARY
# ============================================================

cat("-------------------------------------------------------\n")
cat("CLUSTERING SUMMARY\n")
cat("-------------------------------------------------------\n\n")

summary_tbl <- cluster_assignments %>%
  mutate(org = gsub(" \\(.*\\)", "", org)) %>% 
  left_join(res, by = "org") %>%
  group_by(cluster) %>%
  summarise(
    n_pollsters = n(),
    members     = paste(org, collapse = ", "),
    avg_Lab     = round(mean(Lab, na.rm = TRUE), 1),
    avg_Con     = round(mean(Con, na.rm = TRUE), 1),
    avg_Ref     = round(mean(Ref, na.rm = TRUE), 1),
    avg_LD      = round(mean(LD,  na.rm = TRUE), 1),
    .groups = "drop"
  )

print(summary_tbl)
cat("\n")

# Flag where YouGov sits
yougov_cluster <- cluster_assignments %>%
  filter(str_detect(tolower(org), "yougov")) %>%
  pull(cluster)

if (length(yougov_cluster) > 0) {
  cat(sprintf("YouGov is in Cluster %d\n", yougov_cluster))
  other_members <- cluster_assignments %>%
    filter(cluster == yougov_cluster,
           !str_detect(tolower(org), "yougov")) %>%
    pull(org)
  if (length(other_members) > 0) {
    cat(sprintf("Other members of YouGov's cluster: %s\n",
                paste(other_members, collapse = ", ")))
  } else {
    cat("YouGov is the sole member of its cluster — consistent with an independent panel\n")
  }
} else {
  cat("NOTE: YouGov not found in data — check pollster name spelling\n")
}

cat("\n")
write_csv(summary_tbl, here("output", "cluster_summary.csv"))
cat("Saved: output/cluster_summary.csv\n\n")


