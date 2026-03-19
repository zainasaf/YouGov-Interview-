nclust <- 4
boot_house_weights_multinom <- function(houses) {
  H <- length(houses)
  draw <- sample(houses, size = H, replace = TRUE)
  tab <- table(factor(draw, levels = houses))
  data.frame(org = houses, boot_w = as.numeric(tab))
}
weighted_avg <- function(x, w) {
  valid <- !is.na(x) & !is.na(w)
  if (sum(valid) == 0) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}

poll_avg <- function(polls, date, party_cols = c("Lab","LD", "Ref", "Grn", "SNP", "PC", "Others", "Con"), boot_wts = NULL, window = 30, lambda=.04, n_cap_qtl = .9, ...){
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

polls <- read_csv(here("output", "british_polls_1997_2026.csv")) 
polls26 <- polls %>% 
  filter(start_date > ymd("2024-07-04")) %>% 
  select(-c("UKIP", "Brx")) %>% 
  filter(!is.na(PC)) %>% 
  mutate(obs = row_number()) 


boot_res <- NULL
library(progress)
pb <- progress_bar$new(total=1000)

for(i in 1:1000){

boot_wts <- boot_house_weights_multinom(unique(polls26$org))

polls26r <- polls26 %>%
  rowwise() %>% 
  mutate(ave = poll_avg(polls26, end_date, boot_wts = boot_wts)) %>%
  unnest_wider(ave, names_sep = "_") %>% 
  filter(ave_Ref != 0) %>% 
  ## add some positive probability for those that are zero to make the logit defined
  mutate(across(Lab:Ref, ~ifelse(.x < .1, .1, .x))) %>% 
  ## calculate the logits relative to conservative (reference category is arbitrary)
  mutate(across(Lab:Ref, ~log((.x/100)/(Con/100))), 
         ## add small amount for zero averages
         across(starts_with("ave_"), ~ifelse(.x < .1, .1, .x)),
         ## calculate logits for the predictions relative to conservatives
         across(starts_with("ave_"), ~log((.x/100)/(ave_Con/100)))) %>% 
  ## Calculate residuals - residuals show how different each poll is from the consensus. 
  ## presumably pollsters with similar panels will have similar residuals, while pollsters 
  ## with independent panels will have more unique residuals.
  mutate(across(Lab:Ref, ~.x - get(paste0("ave_", cur_column())))) %>%
  ## keep variables for subsequent analysis
  select(obs, org, end_date, N, Lab:PC)

res <- polls26r %>% group_by(org) %>% 
  summarise(across(Lab:PC, mean)) 
res_mat <- res %>% select(Lab, LD:PC) %>% as.matrix()
rownames(res_mat) <- res$org

if(any(boot_wts$boot_w == 0)){
  excl_org <- boot_wts$org[which(boot_wts$boot_w == 0)]
  res_mat <- res_mat[-which(rownames(res_mat) %in% excl_org), ]
}

res_dist <- 1-cor(t(res_mat))

h <- hclust(as.dist(res_dist), method = "average")

clust_members <- cutree(h, nclust)
clust_members <- as_tibble(clust_members, rownames="org") %>% rename(cluster=value)
polls26c <- left_join(polls26, clust_members, by="org")  %>% filter(!is.na(cluster))
sp26 <- split(polls26c, polls26c$cluster)

cluster_aves <- map_df(sp26, function(x) poll_avg(x, as.Date(Sys.Date()), boot_wts = boot_wts))
boot_res <- bind_rows(boot_res, cluster_aves %>% 
  summarise(across(everything(), ~mean(.x, na.rm=TRUE))))

pb$tick()

}


polls26r <- polls26 %>%
  rowwise() %>% 
  mutate(ave = poll_avg(polls26, end_date, boot_wts = NULL)) %>%
  unnest_wider(ave, names_sep = "_") %>% 
  filter(ave_Ref != 0) %>% 
  ## add some positive probability for those that are zero to make the logit defined
  mutate(across(Lab:Ref, ~ifelse(.x < .1, .1, .x))) %>% 
  ## calculate the logits relative to conservative (reference category is arbitrary)
  mutate(across(Lab:Ref, ~log((.x/100)/(Con/100))), 
         ## add small amount for zero averages
         across(starts_with("ave_"), ~ifelse(.x < .1, .1, .x)),
         ## calculate logits for the predictions relative to conservatives
         across(starts_with("ave_"), ~log((.x/100)/(ave_Con/100)))) %>% 
  ## Calculate residuals - residuals show how different each poll is from the consensus. 
  ## presumably pollsters with similar panels will have similar residuals, while pollsters 
  ## with independent panels will have more unique residuals.
  mutate(across(Lab:Ref, ~.x - get(paste0("ave_", cur_column())))) %>%
  ## keep variables for subsequent analysis
  select(obs, org, end_date, N, Lab:PC)

res <- polls26r %>% group_by(org) %>% 
  summarise(across(Lab:PC, mean)) 
res_mat <- res %>% select(Lab, LD:PC) %>% as.matrix()
rownames(res_mat) <- res$org
res_dist <- 1-cor(t(res_mat))

h <- hclust(as.dist(res_dist), method = "average")

clust_members <- cutree(h, nclust)
clust_members <- as_tibble(clust_members, rownames="org") %>% rename(cluster=value)
polls26c <- left_join(polls26, clust_members, by="org")  %>% filter(!is.na(cluster))
sp26 <- split(polls26c, polls26c$cluster)

cluster_aves <- map_df(sp26, function(x) poll_avg(x, as.Date(Sys.Date()), boot_wts = NULL))
cluster_aves %>% 
  pivot_longer(everything(), names_to = "party", values_to = "pct") %>%
  group_by(party) %>% 
  summarise(pct = mean(pct)) %>%
  left_join(
    boot_res %>% 
      pivot_longer(everything(), names_to = "party", values_to = "pct") %>% 
      group_by(party) %>% 
      summarise(
        lwr = quantile(pct, 0.025, na.rm=TRUE),
        upr = quantile(pct, 0.975, na.rm=TRUE)
      ), 
    by="party")


