library(tidyverse)
library(rvest)
library(flextable)
library(officer)


## This function inspects
# a given table and returns the row numbers that contain any colspan > 1 cell,
# so they can be filtered out downstream.




get_wide_cells <- function(page, tab_num, ...){
  require(dplyr)
  require(purrr)
  .tbl <- page |> html_elements("table") |> pluck(tab_num)
  
  rows <- .tbl |> html_elements("tr")
  
  dat <- lapply(seq_along(rows), function(i){
    
    cells <- rows[[i]] |> html_elements("th, td")
    
    data.frame(
      row = i,
      col = seq_along(cells),
      value = cells |> html_text(trim = TRUE),
      colspan = cells |> html_attr("colspan"),
      stringsAsFactors = FALSE
    )
  }) |> bind_rows()
  
  dat$colspan[is.na(dat$colspan)] <- 1
  dat$colspan <- as.integer(dat$colspan)
  
  out <- dat |> filter(colspan > 1) |> select(row) |> pull() |> unique()  
  out - 1
}



### Wikipedia page with multiple tables, one per
# calendar year of polling. For each election page:
#   1. Read the full HTML
#   2. Extract all tables as a list
#   3. Bind the relevant per-year tables together, dropping merged header rows
#      using get_wide_cells() and also dropping the column header row (row 1)

h2001 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2001_United_Kingdom_general_election"))
tabs <- h2001 %>% html_table()
polls2001 <- bind_rows(
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2001, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2001), 
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2001, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2000), 
  tabs[[5]] %>% filter(!row_number() %in% get_wide_cells(h2001, 5)) %>% filter(row_number() != 1) %>% mutate(year = 1999), 
  tabs[[6]] %>% filter(!row_number() %in% get_wide_cells(h2001, 6)) %>% filter(row_number() != 1) %>% mutate(year = 1998),
  tabs[[7]] %>% filter(!row_number() %in% get_wide_cells(h2001, 7)) %>% filter(row_number() != 1) %>% mutate(year = 1997))

h2005 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2005_United_Kingdom_general_election"))
tabs <- h2005 %>% html_table()
polls2005 <- bind_rows(
  tabs[[2]] %>% filter(!row_number() %in% get_wide_cells(h2005, 2)) %>% filter(row_number() != 1) %>% mutate(year = 2005), 
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2005, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2004), 
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2005, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2003), 
  tabs[[5]] %>% filter(!row_number() %in% get_wide_cells(h2005, 5)) %>% filter(row_number() != 1) %>% mutate(year = 2002),
  tabs[[6]] %>% filter(!row_number() %in% get_wide_cells(h2005, 6)) %>% filter(row_number() != 1) %>% mutate(year = 2001))

h2010 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2010_United_Kingdom_general_election"))
tabs <- h2010 %>% html_table()
polls2010 <- bind_rows(
  tabs[[2]] %>% filter(!row_number() %in% get_wide_cells(h2010, 2)) %>% filter(row_number() != 1) %>% mutate(year = 2010), 
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2010, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2009), 
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2010, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2008), 
  tabs[[5]] %>% filter(!row_number() %in% get_wide_cells(h2010, 5)) %>% filter(row_number() != 1) %>% mutate(year = 2007),
  tabs[[6]] %>% filter(!row_number() %in% get_wide_cells(h2010, 6)) %>% filter(row_number() != 1) %>% mutate(year = 2006), 
  tabs[[7]] %>% filter(!row_number() %in% get_wide_cells(h2010, 7)) %>% filter(row_number() != 1) %>% mutate(year = 2005))

h2015 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2015_United_Kingdom_general_election"))
tabs <- h2015 %>% html_table()
polls2015 <- bind_rows(
  tabs[[2]] %>% filter(!row_number() %in% get_wide_cells(h2015, 2)) %>% filter(row_number() != 1) %>% mutate(year = 2015), 
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2015, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2014), 
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2015, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2013), 
  tabs[[5]] %>% filter(!row_number() %in% get_wide_cells(h2015, 5)) %>% filter(row_number() != 1) %>% mutate(year = 2012),
  tabs[[6]] %>% filter(!row_number() %in% get_wide_cells(h2015, 6)) %>% filter(row_number() != 1) %>% mutate(year = 2011), 
  tabs[[7]] %>% filter(!row_number() %in% get_wide_cells(h2015, 7)) %>% filter(row_number() != 1) %>% mutate(year = 2010))

h2017 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2017_United_Kingdom_general_election"))
tabs <- h2017 %>% html_table()
polls2017 <- bind_rows(
  tabs[[2]] %>% filter(!row_number() %in% get_wide_cells(h2017, 2)) %>% filter(row_number() != 1) %>% mutate(year = 2017), 
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2017, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2016), 
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2017, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2015))

h2019 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2019_United_Kingdom_general_election"))
tabs <- h2019 %>% html_table()
polls2019 <- bind_rows(
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2019, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2019), 
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2019, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2018), 
  tabs[[5]] %>% filter(!row_number() %in% get_wide_cells(h2019, 5)) %>% filter(row_number() != 1) %>% mutate(year = 2017))

h2024 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_2024_United_Kingdom_general_election"))
tabs <- h2024 %>% html_table()
polls2024 <- bind_rows(
  tabs[[5]] %>% filter(!row_number() %in% get_wide_cells(h2024, 5)) %>% filter(row_number() != 1) %>% mutate(year = 2024) %>% rename(Samplesize = "Sample size"), 
  tabs[[6]] %>% filter(!row_number() %in% get_wide_cells(h2024, 6)) %>% filter(row_number() != 1) %>% mutate(year = 2023), 
  tabs[[7]] %>% filter(!row_number() %in% get_wide_cells(h2024, 7)) %>% filter(row_number() != 1) %>% mutate(year = 2022), 
  tabs[[8]] %>% filter(!row_number() %in% get_wide_cells(h2024, 8)) %>% filter(row_number() != 1) %>% mutate(year = 2021), 
  tabs[[9]] %>% filter(!row_number() %in% get_wide_cells(h2024, 9)) %>% filter(row_number() != 1) %>% mutate(year = 2020))

h2026 <- read_html(url("https://en.wikipedia.org/wiki/Opinion_polling_for_the_next_United_Kingdom_general_election#cite_note-394"))
tabs <- h2026 %>% html_table()
polls2026 <- bind_rows(
  tabs[[2]] %>% filter(!row_number() %in% get_wide_cells(h2026, 2)) %>% filter(row_number() != 1) %>% mutate(year = 2026), 
  tabs[[3]] %>% filter(!row_number() %in% get_wide_cells(h2026, 3)) %>% filter(row_number() != 1) %>% mutate(year = 2025),
  tabs[[4]] %>% filter(!row_number() %in% get_wide_cells(h2026, 4)) %>% filter(row_number() != 1) %>% mutate(year = 2024))


polls2001 <- polls2001 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))
polls2005 <- polls2005 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))
polls2010 <- polls2010 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))
polls2015 <- polls2015 %>% mutate(N = as.numeric(gsub(",", "", `Sample size`))) %>% filter(!is.na(N))
polls2017 <- polls2017 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))
polls2019 <- polls2019 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))
polls2024 <- polls2024 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))
polls2026 <- polls2026 %>% mutate(N = as.numeric(gsub(",", "", Samplesize))) %>% filter(!is.na(N))

polls2001 <- polls2001 %>% rename(LD = "Lib Dem")

polls <- bind_rows(
  polls2001, polls2005, polls2010, polls2015, polls2017, polls2019, polls2024, polls2026
)

polls_check <- polls


## CLEAN POLLSTER NAMES

# Wikipedia uses inconsistent column names for the pollster/client field across
# election pages. Coalesce  variants into a single 'pc' column,
# then strip footnote references (e.g. "[1]", "Archived...") 
# Also flag MRP polls (which use a different methodology) and remove them from
# the org name. Drop any rows where the org name looks like it was
# accidentally parsed as a general election title.


polls <- polls %>% 
  mutate(pc = coalesce(`Polling Organisation / Client`, `Polling organisation/client`, `Pollster/client(s)`)) %>%
  mutate(pc = gsub("^(.*) Archived(.*)", "\\1", pc),
         pc = gsub("^([ A-Za-z-]*)[\\/\\[].*", "\\1", pc), 
         Pollster = gsub("^(.*) Archived(.*)", "\\1", Pollster), 
         Pollster =gsub("^([ A-Za-z\\(\\)-]*)[\\/\\[].*$", "\\1", Pollster), 
         Pollster =gsub("^([ A-Za-z\\(\\)-]*)\\[.*$", "\\1", Pollster), 
         org = coalesce(Pollster, pc)) %>% 
  mutate(MRP = ifelse(grepl("MRP", org), "Yes", "No"), 
         org = gsub("[ ]*\\(MRP\\)", "", org), 
         org = trimws(org)) %>% 
  filter(!grepl("general election", org))


## # STANDARDISE POLLSTER NAMES


polls <- polls %>% 
  mutate(org = case_when(
    org == "Angus Reid Public Opinion" ~ "Angus Reid", 
    org == "Angus Reid Strategies" ~ "Angus Reid", 
    org == "BMG" ~ "BMG", 
    org == "BMG Research" ~ "BMG", 
    org == "ComRes" ~ "ComRes", 
    org == "ComRes-" ~ "ComRes", 
    org == "Find Out Now" ~ "Find Out Now", 
    org == "FindOutNow" ~ "Find Out Now", 
    org == "Focaldata" ~ "FocalData", 
    org == "FocalData" ~ "FocalData", 
    org == "ICM" ~ "ICM", 
    org == "ICM Research" ~ "ICM", 
    org == "Ipsos MOR" ~ "Ipsos Mori", 
    org == "Ipsos Mori" ~ "Ipsos Mori", 
    org == "Ipsos MORI" ~ "Ipsos Mori", 
    org == "Ipsos-MORI" ~ "Ipsos Mori", 
    org == "Kantar" ~ "Kantar", 
    org == "Kantar Public" ~ "Kantar", 
    org == "Lord Ashcroft" ~ "Lord Ashcroft", 
    org == "Lord Ashcroft Polls" ~ "Lord Ashcroft", 
    org == "Populus" ~ "Populus", 
    org == "Populus Online" ~ "Populus", 
    org == "Savanta ComRes" ~ "Savanta ComRes", 
    org == "SavantaComRes" ~ "Savanta ComRes", 
    org == "TNS BMRB" ~ "TNS-BMRB", 
    org == "TNS-BMRB" ~ "TNS-BMRB", 
    TRUE ~ org))


# STANDARDISE DATE COLUMN


polls <- polls %>% 
  mutate(dates = coalesce(`Date(s)conducted`, `Date(s)Conducted`, `Datesconducted`, `Dates conducted`))

# SELECT AND HARMONISE PARTY COLUMNS

polls <- polls %>% 
  select(Area, year, dates, org, MRP, N, Lab:Others, UKIP, Grn, SNP, Green, PC, Brx, Ref)
polls <- polls %>% 
  mutate(Grn = coalesce(Grn, Green)) %>% 
  select(-Green)


# PARSE FIELDWORK DATES


polls <- polls %>% 
  mutate(month = str_extract_all(polls$dates, "[A-Z][a-z]{2}")) %>% 
  unnest_wider(month, names_sep = "_") %>% 
  mutate(month_2 = ifelse(is.na(month_2), month_1, month_2))

polls <- polls %>% 
  mutate(yr = str_extract_all(polls$dates, "\\d{4}")) %>% 
  unnest_wider(yr, names_sep = "_") %>% 
  mutate(yr_2 = ifelse(is.na(yr_2), yr_1, yr_2)) %>% 
  mutate(yr_1 = ifelse(is.na(yr_1), year, yr_1), 
         yr_2 = ifelse(is.na(yr_2), year, yr_2))

polls <- polls %>% 
  mutate(dates = gsub("\\d{4}", "", dates)) 

polls <- polls %>% 
  mutate(days = str_extract_all(dates, "\\d*"))
polls$days <- lapply(polls$days, \(x)if(any(x != "")){x[which(x != "")]}else{NA})
polls <- polls %>% unnest_wider(days, names_sep = "_") %>% 
  mutate(days_2 = ifelse(is.na(days_2), days_1, days_2))

polls <- polls %>% 
  mutate(start_date = lubridate::ymd(paste0(yr_1, "-", month_1, "-", days_1)), 
         end_date = lubridate::ymd(paste0(yr_2, "-", month_2, "-", days_2)))

polls <- polls %>% filter(!is.na(start_date))


# PARSE 'OTHERS' COLUMN
# Some Wikipedia tables report minor party shares inside the 'Others' cell as
# a breakdown string 

## Handles those rows separately from rows where Others is a plain number.
#
# For 'breakdown' rows (containing "on"):


ons <- polls %>% filter(grepl("on", Others))
not_ons <- polls %>% filter(!grepl("on", Others))


ons <- ons %>% 
  mutate(pc_in_other = gsub(".*Plaid Cymru on ([0-9*])%.*", "\\1", Others),
         pc_in_other2 = gsub(".*PC on ([0-9*])%.*", "\\1", Others),
         brx_in_other = gsub(".*Brexit Party on ([0-9*])%.*", "\\1", Others),
         grn_in_other = gsub(".*Greens on ([0-9*])%.*", "\\1", Others),
         snp_in_other = gsub(".*SNP on ([0-9*])%.*", "\\1", Others),
         ukip_in_other1 = gsub(".*UK Independence Party on ([0-9*])%.*", "\\1", Others),
         ukip_in_other2 = gsub(".*UKIP on ([0-9*])%.*", "\\1", Others),
         total_other = gsub("^([0-9\\.]*)%.*", "\\1", Others))

grep("parser", ons$Others)

ons$total_other[1] <- "9"
ons$ukip_in_other2[1] <- "3"
ons$grn_in_other[1] <- "1"
ons$snp_in_other[1] <- "1"
ons$pc_in_other2[1] <- "1"
ons$total_other[20] <- "3"
ons$total_other[511] <- "3"
ons$pc_in_other[511] <- "1" 
ons$total_other[1538] <- "4"


ons <- ons %>% 
  mutate(across(contains("in_other"), ~as.numeric(.x)))

ons <- ons %>% 
  mutate(total_other = as.numeric(total_other))

ons <- ons %>% filter(!is.na(total_other))

ons <- ons %>% 
  mutate(diff_other = total_other - rowSums(pick(contains("in_other")), na.rm=TRUE), 
         diff_other = ifelse(diff_other < 0, 0, diff_other))

ons <- ons %>% 
  mutate(across(Lab:Ref, ~as.numeric(gsub("%", "", .x)))) %>% 
  mutate(Others = diff_other, 
         PC = coalesce(PC, pc_in_other, pc_in_other2), 
         Brx = coalesce(Brx, brx_in_other),
         Grn = coalesce(Grn, grn_in_other),
         SNP = coalesce(SNP, snp_in_other),
         UKIP = coalesce(UKIP, ukip_in_other1, ukip_in_other2)) %>% 
  select(-contains("in_other"), -total_other)


not_ons <- not_ons %>% 
  mutate(across(Lab:Ref, ~as.numeric(gsub("%", "", .x))))



# RECOMBINE AND FINALISE
# Rejoin the two splits, sort by date, recalculate 'Others' as the residual
# after summing named party shares (ensuring it is internally consistent), and
# drop rows where Others is implausibly large or negative (data anomalies).

polls <- bind_rows(ons, not_ons)
polls <- polls %>% arrange(start_date)

polls <- polls %>% 
  mutate(pty_pct = rowSums(pick(c(Lab:LD, UKIP:Ref)), na.rm=TRUE)) %>% 
  mutate(Others = 100-pty_pct) %>% 
  filter(Others > 0 & Others < 50) # drop anomalies

polls <- polls %>% 
  select(Area, year, org, MRP, N, Lab:Ref, start_date, end_date)






## write out 2026 data 


# Filter to GB polls within last 30 days
polls_2026_clean_30 <- polls %>%
  filter(year == 2026) %>%
  filter(Area %in% c("GB", "UK") | is.na(Area)) %>%
  filter(MRP == "No") %>%
  filter(!is.na(end_date)) %>%
  filter(end_date <= Sys.Date()) %>%
  filter(end_date >= Sys.Date() - 30)

write.csv(polls_2026_clean_30, here("output", "polls_2026_clean_30.csv"), row.names = FALSE)


poll_2026_clean_30_small <- polls_2026_clean_30 %>% select(org, N, Lab, Con, LD, Others, Grn, SNP, PC, Ref,
                                                            start_date, end_date)


## create table 
ft <- poll_2026_clean_30_small %>%
  flextable() %>%
  set_header_labels(
    org        = "Pollster",
    N          = "Sample",
    Lab        = "Lab",
    Con        = "Con",
    LD         = "LD",
    Others     = "Others",
    Grn        = "Green",
    SNP        = "SNP",
    PC         = "PC",
    Ref        = "Reform",
    start_date = "Start",
    end_date   = "End"
  ) %>%
  theme_vanilla() %>%
  set_table_properties(layout = "fixed") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2C7BB6") %>%
  color(part = "header", color = "white") %>%
  fontsize(size = 8, part = "all") %>%
  align(align = "center", part = "all") %>%
  align(j = "org", align = "left", part = "body") %>%
  # Set explicit column widths in inches — total ~9 inches
  width(j = "org",        width = 1.4)  %>%
  width(j = "N",          width = 0.7)  %>%
  width(j = "Lab",        width = 0.4)  %>%
  width(j = "Con",        width = 0.4)  %>%
  width(j = "LD",         width = 0.4)  %>%
  width(j = "Others",     width = 0.45) %>%
  width(j = "Grn",        width = 0.45) %>%
  width(j = "SNP",        width = 0.4)  %>%
  width(j = "PC",         width = 0.35) %>%
  width(j = "Ref",        width = 0.6)  %>%
  width(j = "start_date", width = 0.8)  %>%
  width(j = "end_date",   width = 0.8)

# Export to Word
doc <- read_docx() %>%
  body_add_par("Table 1: UK Polling Data — Last 30 Days (2026)",
               style = "heading 2") %>%
  body_add_flextable(ft)

print(doc, target = here("output", "table_polls_2026.docx"))


## pre 2015 election - 2024

# Define election dates
election_dates <- as.Date(c(
  "2024-07-04",
  "2019-12-12", 
  "2017-06-08",
  "2015-05-07",
  "2010-05-06",
  "2005-05-05",
  "2001-06-07",
  "1997-05-01"
))

# Filter to polls within 30 days before each election
polls_pre_election <- polls %>%
  filter(
    # For each poll, check if it falls in any election's 30-day window
    map_lgl(end_date, function(d) {
      any(d >= (election_dates - 30) & d < election_dates)
    })
  ) %>%
  # Tag which election each poll belongs to
  mutate(
    election = map_chr(end_date, function(d) {
      idx <- which(d >= (election_dates - 30) & d < election_dates)
      as.character(format(election_dates[idx], "%Y"))
    })
  ) %>%
  arrange(election, desc(end_date))

# Check how many polls per election
cat("Polls per election window:\n")
polls_pre_election %>%
  count(election) %>%
  print()


write.csv(polls_pre_election, here("output", "polls_pre_election_30d.csv"), row.names = FALSE)



write.csv(polls, here("output", "british_polls_1997_2026.csv"), row.names = FALSE)






