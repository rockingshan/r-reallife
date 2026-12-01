library(tidyverse)
library(dplyr)
library(openxlsx)
library(stringr)
library(readxl)


active_to_msr_format <- function() {
  list_active = read.csv(file.choose())
  list_active1 = list_active %>%
    filter(!(PLAN_CODE == '')) %>%
    select(
      CUSTOMER_NBR,
      CONTRACT_NUMBER,
      ENTITY_CODE,
      LCO_CITY,
      STB,
      SERVICE_CODE,
      SERVICE_NAME,
      PLAN_NAME
    ) %>%
    filter(!(PLAN_NAME == 'DPO Promotional Bundle')) %>%
    filter(!(PLAN_NAME == 'zDelete Pairing')) %>%
    filter(!(PLAN_NAME == 'All Channel Special Pack')) %>%
    unique()
  pack_details = read.csv(file.choose()) %>%
    select(Service.Code, Broadcaster) %>%
    unique()
  colnames(pack_details)[1] = "SERVICE_CODE"
  colnames(pack_details)[2] = "Broadcaster.Name"
  pack_details = pack_details %>%
    filter(
      !Broadcaster.Name %in%
        c(
          "IndiaCast Media Distribution Pvt. Ltd.",
          "Star India Pvt. Ltd.",
          "Free"
        )
    )
  list_active1$SERVICE_NAME <- ifelse(
    grepl("^MBIL", list_active1$SERVICE_CODE),
    list_active1$PLAN_NAME,
    list_active1$SERVICE_NAME
  )
  colnames(list_active1)[8] = "Plan.Name"
  listActiveBroadcast = merge(
    list_active1,
    pack_details,
    by = "SERVICE_CODE",
    all.x = T
  ) %>%
    filter(!(is.na(Broadcaster.Name)))
  listActiveCount = listActiveBroadcast %>%
    group_by(LCO_CITY, Broadcaster.Name, Plan.Name, SERVICE_NAME) %>%
    summarise(Active.Cust = n())

  # This is deliberately calculated before the broadcaster mapping: a customer
  # with more than one subscribed service must still be counted only once.
  citySubscriberCount = list_active1 %>%
    mutate(
      LCO_CITY = na_if(str_trim(as.character(LCO_CITY)), ""),
      CUSTOMER_NBR = na_if(str_trim(as.character(CUSTOMER_NBR)), "")
    ) %>%
    filter(!is.na(LCO_CITY), !is.na(CUSTOMER_NBR)) %>%
    distinct(LCO_CITY, CUSTOMER_NBR) %>%
    count(LCO_CITY, name = "Unique.Subscribers")

  return(list(
    msr = listActiveCount,
    city_subscribers = citySubscriberCount
  ))
}

# The box-count file is normally named .XLS, even though it is an .xlsx file.
# read_xlsx() is used intentionally so that it can read that file correctly.
read_box_count_targets <- function() {
  message("Select the state HD/SD box-count workbook for weekly reconciliation.")
  box_count_file <- file.choose()
  box_count_raw <- readxl::read_xlsx(box_count_file, col_names = FALSE)

  if (nrow(box_count_raw) < 3 || ncol(box_count_raw) < 6) {
    stop("The box-count workbook must contain HD/SD rows and four weekly count columns.")
  }

  weekly_values <- box_count_raw[-c(1, 2), 3:6, drop = FALSE] %>%
    mutate(across(everything(), ~ suppressWarnings(as.numeric(.x))))
  targets <- colSums(weekly_values, na.rm = TRUE)

  if (any(is.na(targets)) || any(targets <= 0)) {
    stop("Could not calculate valid weekly totals from columns C:F of the box-count workbook.")
  }

  names(targets) <- c(
    "No.of.Subs.On.7th.Day",
    "No.of.Subs.On.14th.Day",
    "No.of.Subs.On.21st.Day",
    "No.of.Subs.On.28th.Day"
  )
  targets
}

# Reconciles a weekly city total exactly to the corresponding box-count total.
# Whole subscribers are apportioned proportionally; any rounding remainder is
# assigned at random, weighted towards the larger cities.
reconcile_city_counts <- function(city_counts, target_total) {
  current_total <- sum(city_counts)
  difference <- as.integer(round(target_total - current_total))

  if (difference == 0) {
    return(as.integer(city_counts))
  }
  if (length(city_counts) == 0 || current_total == 0) {
    stop("Cannot reconcile a non-zero difference because there are no city subscriber counts.")
  }
  if (difference < 0 && abs(difference) > current_total) {
    stop("The box-count target is below zero after reconciliation.")
  }

  adjustment_size <- abs(difference)
  base_adjustment <- floor(adjustment_size * city_counts / current_total)
  remaining_adjustment <- adjustment_size - sum(base_adjustment)

  if (remaining_adjustment > 0) {
    # For subtraction, retain capacity so no city can become negative.
    weights <- if (difference > 0) city_counts else city_counts - base_adjustment
    eligible <- which(weights > 0)
    selected <- sample(
      eligible,
      size = remaining_adjustment,
      replace = FALSE,
      prob = weights[eligible]
    )
    base_adjustment[selected] <- base_adjustment[selected] + 1
  }

  as.integer(city_counts + sign(difference) * base_adjustment)
}
###Single cas code pack names from gdrive
#bouquet_names = read.csv(sprintf(
#  "https://drive.google.com/u/0/uc?id=1yk7CDbZghpUUZzWmGbmQyz44baVr688s&export=download"
#)) ###pre 2024 package update link
bouquet_names = read.csv(file.choose()) # special if need add manually
bouquet_names = bouquet_names %>% add_row(Bouquet = "Bronze Basic")

#singlecode pak
singlepack_7 = read.csv(file.choose())
singlepack_14 = read.csv(file.choose())
singlepack_21 = read.csv(file.choose())
singlepack_28 = read.csv(file.choose())

bundles = read.csv(file.choose()) #import bundle plans alacarte file MQ folder

active7th = active_to_msr_format()
msrAll7th = active7th$msr
colnames(msrAll7th)[5] <- 'No.of.Subs.On.7th.Day'
active14th = active_to_msr_format()
msrAll14th = active14th$msr
colnames(msrAll14th)[5] <- 'No.of.Subs.On.14th.Day'
active21th = active_to_msr_format()
msrAll21th = active21th$msr
colnames(msrAll21th)[5] <- 'No.of.Subs.On.21st.Day'
active28th = active_to_msr_format()
msrAll28th = active28th$msr
colnames(msrAll28th)[5] <- 'No.of.Subs.On.28th.Day'

# LCO_CITY-wise unique CUSTOMER_NBR count for each weekly active file.
# The selected state HD/SD box-count workbook provides the four target totals.
citySubscriberCounts = reduce(
  list(
    active7th$city_subscribers,
    active14th$city_subscribers,
    active21th$city_subscribers,
    active28th$city_subscribers
  ),
  full_join,
  by = "LCO_CITY"
)
colnames(citySubscriberCounts) <- c(
  "LCO_CITY",
  "No.of.Subs.On.7th.Day",
  "No.of.Subs.On.14th.Day",
  "No.of.Subs.On.21st.Day",
  "No.of.Subs.On.28th.Day"
)
citySubscriberCounts[is.na(citySubscriberCounts)] <- 0

boxCountTargets = read_box_count_targets()
weeklyColumns = names(boxCountTargets)
for (weeklyColumn in weeklyColumns) {
  citySubscriberCounts[[weeklyColumn]] <- reconcile_city_counts(
    citySubscriberCounts[[weeklyColumn]],
    boxCountTargets[[weeklyColumn]]
  )
}

if (!all(colSums(citySubscriberCounts[weeklyColumns]) == boxCountTargets)) {
  stop("LCO_CITY reconciliation failed: weekly totals do not match the box-count workbook.")
}

citySubscriberCounts = citySubscriberCounts %>%
  arrange(LCO_CITY)

# Add a final column-wise total row; do not calculate a total for each city.
citySubscriberCounts = bind_rows(
  citySubscriberCounts,
  tibble(
    LCO_CITY = "Total",
    !!!as.list(colSums(citySubscriberCounts[weeklyColumns]))
  )
)

##plan name replaced if changes done mid month. check end of script for the finction body
#msrAll28th <- clean_plan_and_service_names(msrAll28th)
#
msrAllCombo = merge(msrAll7th, msrAll14th, all = T)
msrAllCombo = merge(msrAllCombo, msrAll21th, all = T)
msrAllCombo = merge(msrAllCombo, msrAll28th, all = T)
msrAllCombo[is.na(msrAllCombo)] <- 0
msrAllCombo = msrAllCombo %>%
  mutate(
    Monthly.Subs.of.the.Channel = rowMeans(select(
      msrAllCombo,
      starts_with("No.of")
    ))
  )
##
#msrAllCombo = read.csv(file.choose())

msrAlacarte = msrAllCombo %>% filter((Plan.Name %in% bundles$Plan.Name))
msrAlacarteSub = msrAlacarte %>%
  filter((SERVICE_NAME %in% c("Sidharth Odia Pack-1", "Odisha Tv Bouqet 1")))
msrAlacarte = msrAlacarte %>%
  filter(!(SERVICE_NAME %in% c("Sidharth Odia Pack-1", "Odisha Tv Bouqet 1")))
#colnames(msrAlacarte)[1] <- 'Broadcaster.Name'
#colnames(msrAlacarte)[2] <- 'Plan.Name'
msrBouquet = msrAllCombo %>% filter(!(Plan.Name %in% bundles$Plan.Name))
msrBouquet = rbind(msrBouquet, msrAlacarteSub)
#colnames(msrBouquet)[1] <- 'Broadcaster.Name'
#colnames(msrBouquet)[2] = "Plan.Name"
colnames(msrBouquet)[4] = "Bouquet"

##service to channel block\
pack = read.csv(file.choose()) %>%
  select(Service.Code, Channel, Broadcaster) %>%
  unique()
pack = pack %>%
  filter(
    !Broadcaster %in%
      c("IndiaCast Media Distribution Pvt. Ltd.", "Star India Pvt. Ltd.")
  )
service = read.csv(file.choose()) %>%
  select(Service.Code, Service.Name) %>%
  unique()
serviceChannel = merge(service, pack) %>%
  select(Service.Name, Channel) %>%
  unique()
colnames(serviceChannel)[1] = "SERVICE_NAME"

####
msrAlacarte = merge(msrAlacarte, serviceChannel, all.x = T)

#msrAlacarte = read.csv(file.choose())

####work on Bouqets#######
msrBouquet = msrBouquet %>%
  filter(
    !(Broadcaster.Name %in%
      c("ABP News Network Pvt Limited", "Free to AIR", "Republic TV", "DD"))
  )
#msrBouquet_new = msrBouquet %>% filter(Bouquet %in% bouquet_names$Bouquet) %>% select(LCO_CITY,Broadcaster.Name,Plan.Name,Bouquet,No.of.Subs.On.7th.Day,No.of.Subs.On.14th.Day,
#                                                                                   No.of.Subs.On.21st.Day,No.of.Subs.On.28th.Day,Monthly.Subs.of.the.Channel)
msrBouquet_new_7 = msrBouquet %>%
  filter(Bouquet %in% bouquet_names$Bouquet) %>%
  select(LCO_CITY, Plan.Name, No.of.Subs.On.7th.Day) %>%
  unique()
msrBouquet_new_14 = msrBouquet %>%
  filter(Bouquet %in% bouquet_names$Bouquet) %>%
  select(LCO_CITY, Plan.Name, No.of.Subs.On.14th.Day) %>%
  unique()
msrBouquet_new_21 = msrBouquet %>%
  filter(Bouquet %in% bouquet_names$Bouquet) %>%
  select(LCO_CITY, Plan.Name, No.of.Subs.On.21st.Day) %>%
  unique()
msrBouquet_new_28 = msrBouquet %>%
  filter(Bouquet %in% bouquet_names$Bouquet) %>%
  select(LCO_CITY, Plan.Name, No.of.Subs.On.28th.Day) %>%
  unique()
#msrBouquet_new_avg = msrBouquet %>% select(LCO_CITY,Plan.Name,Monthly.Subs.of.the.Channel) %>% unique()

msrBouquet_new_7_pk = merge(msrBouquet_new_7, singlepack_7, all.y = F) %>%
  unique() %>%
  unite(combined, c('Plan.Name', 'Bouquet'), sep = "|")
msrBouquet_new_14_pk = merge(msrBouquet_new_14, singlepack_14, all.y = F) %>%
  unique() %>%
  unite(combined, c('Plan.Name', 'Bouquet'), sep = "|")
msrBouquet_new_21_pk = merge(msrBouquet_new_21, singlepack_21, all.y = F) %>%
  unique() %>%
  unite(combined, c('Plan.Name', 'Bouquet'), sep = "|")
msrBouquet_new_28_pk = merge(msrBouquet_new_28, singlepack_28, all.y = F) %>%
  unique() %>%
  unite(combined, c('Plan.Name', 'Bouquet'), sep = "|")

msrBouquet_combo_new = merge(msrBouquet_new_7_pk, msrBouquet_new_14_pk, all = T)
msrBouquet_combo_new = merge(
  msrBouquet_combo_new,
  msrBouquet_new_21_pk,
  all = T
)
msrBouquet_combo_new = merge(
  msrBouquet_combo_new,
  msrBouquet_new_28_pk,
  all = T
) %>%
  separate(combined, into = c("Plan.Name", "Bouquet"), sep = "\\|")

msrBouquet_combo_new[is.na(msrBouquet_combo_new)] <- 0
msrBouquet_combo_new$No.of.Subs.On.7th.Day = as.numeric(
  msrBouquet_combo_new$No.of.Subs.On.7th.Day
)
msrBouquet_combo_new$No.of.Subs.On.14th.Day = as.numeric(
  msrBouquet_combo_new$No.of.Subs.On.14th.Day
)
msrBouquet_combo_new$No.of.Subs.On.21st.Day = as.numeric(
  msrBouquet_combo_new$No.of.Subs.On.21st.Day
)
msrBouquet_combo_new$No.of.Subs.On.28th.Day = as.numeric(
  msrBouquet_combo_new$No.of.Subs.On.28th.Day
)
msrBouquet_combo_new = msrBouquet_combo_new %>%
  mutate(
    Monthly.Subs.of.the.Channel = rowMeans(select(
      msrBouquet_combo_new,
      starts_with("No.of")
    ))
  )

msrBouquet_combo_new_bouq = msrBouquet_combo_new %>%
  filter(X == 'Bouquet') %>%
  select(
    LCO_CITY,
    Broadcaster.Name,
    Plan.Name,
    Bouquet,
    No.of.Subs.On.7th.Day,
    No.of.Subs.On.14th.Day,
    No.of.Subs.On.21st.Day,
    No.of.Subs.On.28th.Day,
    Monthly.Subs.of.the.Channel
  )
##calculate old process
msrBouquet_old = msrBouquet %>% filter(!(Bouquet %in% bouquet_names$Bouquet))
msrBouquet_old_filterred = msrBouquet_old %>%
  select(
    LCO_CITY,
    Broadcaster.Name,
    Plan.Name,
    Bouquet,
    No.of.Subs.On.7th.Day,
    No.of.Subs.On.14th.Day,
    No.of.Subs.On.21st.Day,
    No.of.Subs.On.28th.Day,
    Monthly.Subs.of.the.Channel
  ) %>%
  distinct() %>%
  na.omit()
##add single cas code pack
msrBouquet_bq_all = rbind(msrBouquet_old_filterred, msrBouquet_combo_new_bouq)

###Fix obsolete bouquets AND NAME PROBLEMS####
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "WBD Kids SD NT2"
] <- "WBD Life SD NT2"
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "WBD Kids HD NT2"
] <- "WBD Life HD NT2"
msrBouquet_bq_all$Plan.Name[
  msrBouquet_bq_all$Plan.Name == "WBD Kids SD NT2 @ 14"
] <- "WBD Life SD NT2 @ 14"
msrBouquet_bq_all$Plan.Name[
  msrBouquet_bq_all$Plan.Name == "WBD Kids HD NT2 @ 22"
] <- "WBD Life HD NT2 @ 22"
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "COLORS WALA BANGLA BUDGET HD NT2"
] <- "COLORS WALA BANGLA VALUE HD NT2"
msrBouquet_bq_all$Plan.Name[
  msrBouquet_bq_all$Plan.Name == "COLORS WALA BANGLA BUDGET HD NT2 @ 32"
] <- "COLORS WALA BANGLA VALUE HD NT2 @ 54"
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "Colors WalaHindi Budget Plus NT2"
] <- "Colors WalaHindi Value Plus NT2"
msrBouquet_bq_all$Plan.Name[
  msrBouquet_bq_all$Plan.Name == "Colors WalaHindi Budget Plus NT2 @ 25"
] <- "Colors WalaHindi Value Plus NT2 @ 34"

msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "Zee All-In-One Pack Bangla HD (A)"
] <- "Zee All-In-One Pack Bangla HD A"
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "Zee All-in-One Pack Hindi SD (A)"
] <- "Zee All-in-One Pack Hindi SD A"
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "Zee All-In-One Pack Hindi HD (A)"
] <- "Zee All-In-One Pack Hindi HD A"
msrBouquet_bq_all$Plan.Name[
  msrBouquet_bq_all$Plan.Name == "Happy India Smart -Bangla 2.0 @ 56"
] <- "Happy India Smart - Bangla 2.0 @ 56"
msrBouquet_bq_all$Bouquet[
  msrBouquet_bq_all$Bouquet == "Happy India Smart -Bangla 2.0"
] <- "Happy India Smart - Bangla 2.0"

##rename bouquet/broadcaster names (old report name = new output name)
bouquet_rename <- c(
  "Bennet Coleman & Company Ltd" = "Times Horizon Private Limited",
  "Sidharth Odia Pack-1" = "Sidharth Odia Pack",
  "Odisha Tv Bouquet 1" = "Tarang Bouquet",
  "Odisha Tv Bouqet 1" = "Tarang Bouquet",
  "IN10 Value Pack" = "Epic Value Pack"
)
for (col in c("Broadcaster.Name", "Bouquet")) {
  key <- str_squish(msrBouquet_bq_all[[col]])
  msrBouquet_bq_all[[col]] <- ifelse(
    key %in% names(bouquet_rename),
    bouquet_rename[key],
    msrBouquet_bq_all[[col]]
  )
}

##all bouqet count
msrBouqRpt = msrBouquet_bq_all %>%
  group_by(Broadcaster.Name, Bouquet) %>%
  summarize(
    'Active_7th' = sum(No.of.Subs.On.7th.Day),
    'Active_14th' = sum(No.of.Subs.On.14th.Day),
    'Active_21st' = sum(No.of.Subs.On.21st.Day),
    'Active_28th' = sum(No.of.Subs.On.28th.Day),
    'Average' = sum(Monthly.Subs.of.the.Channel)
  )

##finding DPO count
msrBouqRptPlan = msrBouquet_bq_all %>%
  group_by(Broadcaster.Name, Plan.Name, Bouquet) %>%
  summarize(
    'Active_7th' = sum(No.of.Subs.On.7th.Day),
    'Active_14th' = sum(No.of.Subs.On.14th.Day),
    'Active_21st' = sum(No.of.Subs.On.21st.Day),
    'Active_28th' = sum(No.of.Subs.On.28th.Day),
    'Average' = sum(Monthly.Subs.of.the.Channel)
  )
##areawise bouquet count
msrBouqAreaRpt = msrBouquet_bq_all %>%
  group_by(LCO_CITY, Broadcaster.Name, Bouquet) %>%
  summarize(
    'Active_7th' = sum(No.of.Subs.On.7th.Day),
    'Active_14th' = sum(No.of.Subs.On.14th.Day),
    'Active_21st' = sum(No.of.Subs.On.21st.Day),
    'Active_28th' = sum(No.of.Subs.On.28th.Day),
    'Average' = sum(Monthly.Subs.of.the.Channel)
  )

####work on Alacarte####
msrAlacarte = msrAlacarte %>%
  filter(
    !(Broadcaster.Name %in%
      c("ABP News Network Pvt Limited", "Free to AIR", "Republic TV", "DD"))
  )
msrAlacarte_filterred = msrAlacarte %>%
  select(
    LCO_CITY,
    Broadcaster.Name,
    Plan.Name,
    Channel,
    No.of.Subs.On.7th.Day,
    No.of.Subs.On.14th.Day,
    No.of.Subs.On.21st.Day,
    No.of.Subs.On.28th.Day,
    Monthly.Subs.of.the.Channel
  ) %>%
  distinct() %>%
  na.omit()
msrAlacarte_singlecas = msrBouquet_combo_new %>%
  filter(X == 'Alacarte') %>%
  select(
    LCO_CITY,
    Broadcaster.Name,
    Plan.Name,
    Bouquet,
    No.of.Subs.On.7th.Day,
    No.of.Subs.On.14th.Day,
    No.of.Subs.On.21st.Day,
    No.of.Subs.On.28th.Day,
    Monthly.Subs.of.the.Channel
  )
colnames(msrAlacarte_singlecas)[4] <- 'Channel'

##join alacarte
msrAlacarte_final = rbind(msrAlacarte_filterred, msrAlacarte_singlecas)
msrAlacarte_final <- msrAlacarte_final %>%
  filter(
    !(Channel == "Sun Bangla HD" &
      Broadcaster.Name == "Eenadu Television Pvt Ltd")
  )

##rename alacarte channels (old report name = new output name)
channel_rename <- c(
  "BBC News" = "BBC World News",
  "Cartoon Network HD +" = "Cartoon Network HD+",
  "EuroSport Hd" = "EuroSport Hd",
  "Epic" = "Epic TV",
  "Gubbare" = "Epic Kids",
  "Ishara TV" = "Epic Parivar",
  "Cineplex HD" = "Colors Cineplex HD",
  "CNBC Awaaz" = "CNBC Awaz",
  "CNBC TV18 Prime HD" = "CNBC TV18 Prime",
  "Disney" = "Disney Channel",
  "History Tv 18" = "The History Channel",
  "Nick HD" = "Nick HD+",
  "NDTV Profit/ Prime" = "NDTV Profit",
  "Sidharth Bhakti" = "Sidharth Utsav",
  "Aath" = "Sony Aath",
  "Bbc Earth" = "Sony Bbc Earth",
  "Bbc Earth Hd" = "Sony Bbc Earth Hd",
  "Marathi" = "Sony Marathi",
  "Sony Sports Ten 3" = "Sony Sports Ten 3 Hindi",
  "Sony Sports Ten 3 Hd" = "Sony Sports Ten 3 Hindi Hd",
  "Yay" = "Sony Yay!",
  "Gemini Movies" = "Sun Gemini Movies",
  "Gemini TV" = "Sun Gemini TV",
  "Surya Movies" = "Sun Surya Movies",
  "Surya TV" = "Sun Surya TV",
  "Udaya Movies" = "Sun Udaya Movies",
  "Udaya TV" = "Sun Udaya TV",
  "Prarthana" = "Prarthana Life",
  "Times Now HD" = "Times Now World (HD)",
  "Tn Navbharat Hd" = "Times Now Navbharat HD",
  "& Xplor HD" = "& Xplore HD",
  "24 Ghanta" = "Zee 24 Ghanta",
  "Zee Salaam" = "Salaam TV",
  "Zee Hindustan" = "Zee Bharat",
  "Zee Delhi NCR" = "Zee Delhi NCR Haryana"
)
ch_key <- str_squish(msrAlacarte_final$Channel)
msrAlacarte_final$Channel <- ifelse(
  ch_key %in% names(channel_rename),
  channel_rename[ch_key],
  msrAlacarte_final$Channel
)


msrAlaRpt = msrAlacarte_final %>%
  group_by(Broadcaster.Name, Channel) %>%
  summarize(
    'Active_7th' = sum(No.of.Subs.On.7th.Day),
    'Active_14th' = sum(No.of.Subs.On.14th.Day),
    'Active_21st' = sum(No.of.Subs.On.21st.Day),
    'Active_28th' = sum(No.of.Subs.On.28th.Day),
    'Average' = sum(Monthly.Subs.of.the.Channel)
  )
###planwise
msrAlaRptPlan = msrAlacarte_final %>%
  group_by(Broadcaster.Name, Plan.Name, Channel) %>%
  summarize(
    'Active_7th' = sum(No.of.Subs.On.7th.Day),
    'Active_14th' = sum(No.of.Subs.On.14th.Day),
    'Active_21st' = sum(No.of.Subs.On.21st.Day),
    'Active_28th' = sum(No.of.Subs.On.28th.Day),
    'Average' = sum(Monthly.Subs.of.the.Channel)
  )
##areawise
msrAlaAreaRpt = msrAlacarte_final %>%
  group_by(Broadcaster.Name, LCO_CITY, Channel) %>%
  summarize(
    'Active_7th' = sum(No.of.Subs.On.7th.Day),
    'Active_14th' = sum(No.of.Subs.On.14th.Day),
    'Active_21st' = sum(No.of.Subs.On.21st.Day),
    'Active_28th' = sum(No.of.Subs.On.28th.Day),
    'Average' = sum(Monthly.Subs.of.the.Channel)
  )


# -------- MSR_Report_all --------
wb1 <- createWorkbook()

addWorksheet(wb1, "Bouquet")
writeData(wb1, "Bouquet", as.data.frame(msrBouqRpt))

addWorksheet(wb1, "Alacarte")
writeData(wb1, "Alacarte", as.data.frame(msrAlaRpt))

saveWorkbook(wb1, "Output/MSR_Report_all_November26.xlsx", overwrite = TRUE)


# -------- Planwise --------
wb2 <- createWorkbook()

addWorksheet(wb2, "Bouquet")
writeData(wb2, "Bouquet", as.data.frame(msrBouqRptPlan))

addWorksheet(wb2, "Alacarte")
writeData(wb2, "Alacarte", as.data.frame(msrAlaRptPlan))

saveWorkbook(wb2, "Output/MSR_Report_Planwise_all_November26.xlsx", overwrite = TRUE)


# -------- Areawise --------
wb3 <- createWorkbook()

addWorksheet(wb3, "Area_Bouquet")
writeData(wb3, "Area_Bouquet", as.data.frame(msrBouqAreaRpt))

addWorksheet(wb3, "Area_Alacarte")
writeData(wb3, "Area_Alacarte", as.data.frame(msrAlaAreaRpt))

saveWorkbook(wb3, "Output/MSR_Report_Areawise_all_November26.xlsx", overwrite = TRUE)


# -------- LCO_CITY-wise unique active subscribers --------
wb4 <- createWorkbook()
addWorksheet(wb4, "LCO_CITY_Unique_Subs")
writeData(wb4, "LCO_CITY_Unique_Subs", as.data.frame(citySubscriberCounts))

saveWorkbook(
  wb4,
  "Output/MSR_Report_LCO_CITY_Unique_Subs_November26.xlsx",
  overwrite = TRUE
)







###below part- not for main script- run ocassionaly if required ###
###Weekly LCO wise Active customer for SITI ####
lco_details = read.csv(file.choose())
lco_details$Lco.Code <- gsub("'", "", lco_details$Lco.Code)
lco_details <- lco_details %>% select(Lco.Code, Business.Name, City)
lco_details$City = gsub("Bakrahat", "Kolkata", lco_details$City)
lco_details$City = gsub("Howrah", "Kolkata", lco_details$City)
lco_details$City = gsub("Purulia", "Bankura", lco_details$City)
#bouquet report full month at once
bq_report = read.csv(file.choose())
bq_report1 = bq_report %>%
  filter(!(CHANNEL_NAME_5 == '')) %>%
  filter(!(CHANNEL_NAME_5 == 'zDelete Pairing')) %>%
  select(Cust.Id, Week, Lco.Code) %>%
  unique()
bq_report_count = bq_report1 %>%
  group_by(Lco.Code, Week) %>%
  summarise(Active.Cust = n())
bq_report_proper = bq_report_count %>%
  pivot_wider(names_from = Week, values_from = Active.Cust) %>%
  replace_na(list(`1` = 0, `2` = 0, `3` = 0, `4` = 0))
colnames(bq_report_proper) <- c(
  "Lco.Code",
  "No.of.Subs.On.7th.Day",
  "No.of.Subs.On.14th.Day",
  "No.of.Subs.On.21st.Day",
  "No.of.Subs.On.28th.Day"
)
bq_report_proper = bq_report_proper %>%
  mutate(Average = rowMeans(across(where(is.numeric)), na.rm = TRUE))
bq_report_area = merge(bq_report_proper, lco_details, all.x = T, all.y = F)
bq_report_area = bq_report_area %>%
  select(
    Lco.Code,
    Business.Name,
    City,
    No.of.Subs.On.7th.Day,
    No.of.Subs.On.14th.Day,
    No.of.Subs.On.21st.Day,
    No.of.Subs.On.28th.Day,
    Average
  )
write.csv(bq_report_area, "Weekly_Active_subs_November26.csv", row.names = F)


####plan name replacements if changes done####
clean_plan_and_service_names <- function(df) {
  # Plan.Name replacements (NewData -> CurrentData)
  plan_name_replacements <- c(
    "Disney Kids Pack HD @ 20" = "Disney Kids Pack HD NT2 @ 18",
    "Disney Kids Pack @ 17" = "Disney Kids Pack NT2 @ 15",
    "Happy India English Delight 2.0 @ 13" = "Happy IndiaEnglish Delight NT2 @ 13",
    "Happy India Smart -Bangla 2.0 @ 56" = "Happy IndiaSmart - Bangla NT2 @ 51",
    "Happy India Smart - Hindi 2.0 @ 53" = "Happy IndiaSmart - Hindi NT2 @ 48",
    "Happy India Smart 2.0 - South 1 @ 28" = "Happy IndiaSmart - South 1 NT2 @ 26",
    "Happy India Smart HD - Bangla 2.0 @ 35" = "Happy IndiaSmart HD - Bangla NT2 @ 86",
    "Happy India Smart HD - Hindi 2.0 @ 33" = "Happy IndiaSmart HD - Hindi NT2 @ 83",
    "Happy India Smart Plus - Hindi 2.0 @ 90" = "Happy IndiaSmart Plus - Hindi NT2 @ 87",
    "Happy India Smart Plus - Bangla 2.0 @ 93" = "Happy IndiaSmart Plus -Bangla NT2 @ 91",
    "Happy India Sports Action 2.0 @ 50" = "Happy IndiaSports Action NT2 @ 49",
    "WBD Family HD @ 28" = "WBD Family HD NT2 @ 24",
    "WBD Family SD @ 17" = "WBD Family SD NT2 @ 15",
    "WBD Life HD @ 26" = "WBD Life HD NT2 @ 22",
    "WBD Life SD @ 15" = "WBD Life SD NT2 @ 14",
    "ZMCL - East Pack SD @ 1" = "ZMCL- East Pack NT2 @ 0.88",
    "Zee All-In-One Pack Bangla HD (A) @ 99" = "Zee Family Pack Bangla HD NT2 @ 89",
    "Zee All-in-One Pack Bangla SD (A) @ 59" = "Zee Family Pack Bangla SD NT2 @ 54",
    "Zee All-In-One Pack Hindi HD (A) @ 89" = "Zee Family Pack Hindi HD NT2 @ 79",
    "Zee All-in-One Pack Hindi SD (A) @ 53" = "Zee Family Pack Hindi SD NT2 @ 47"
  )

  # SERVICE_NAME replacements (NewData -> CurrentData)
  service_name_replacements <- c(
    "Happy India Smart -Bangla 2.0" = "Happy IndiaSmart - Bangla NT2",
    "Zee All-in-One Pack Bangla SD (A)" = "Zee Family Pack Bangla SD NT2",
    "Happy India Sports Action 2.0" = "Happy IndiaSports Action NT2",
    "Happy India Smart - Hindi 2.0" = "Happy IndiaSmart - Hindi NT2",
    "Zee All-in-One Pack Hindi SD (A)" = "Zee Family Pack Hindi SD NT2",
    "Disney Kids Pack" = "Disney Kids Pack NT2",
    "WBD Family SD" = "WBD Family SD NT2",
    "WBD Life SD" = "WBD Life SD NT2",
    "Zee All-In-One Pack Hindi HD (A)" = "Zee Family Pack Hindi HD NT2",
    "Happy India Smart HD - Bangla 2.0" = "Happy IndiaSmart HD - Bangla NT2",
    "Zee All-In-One Pack Bangla HD (A)" = "Zee Family Pack Bangla HD NT2",
    "Happy India Smart Plus - Bangla 2.0" = "Happy IndiaSmart Plus -Bangla NT2",
    "Happy India Smart 2.0 - South 1" = "Happy IndiaSmart - South 1 NT2",
    "ZMCL - East Pack SD" = "ZMCL- East Pack NT2",
    "WBD Family HD" = "WBD Family HD NT2",
    "WBD Life HD" = "WBD Life HD NT2",
    "Happy India Smart HD - Hindi 2.0" = "Happy IndiaSmart HD - Hindi NT2",
    "Happy India Smart Plus - Hindi 2.0" = "Happy IndiaSmart Plus - Hindi NT2",
    "Happy India English Delight 2.0" = "Happy IndiaEnglish Delight NT2"
  )

  # Replace Plan.Name
  df$Plan.Name <- ifelse(
    df$Plan.Name %in% names(plan_name_replacements),
    plan_name_replacements[df$Plan.Name],
    df$Plan.Name
  )

  # Replace SERVICE_NAME
  if ("SERVICE_NAME" %in% names(df)) {
    df$SERVICE_NAME <- ifelse(
      df$SERVICE_NAME %in% names(service_name_replacements),
      service_name_replacements[df$SERVICE_NAME],
      df$SERVICE_NAME
    )
  } else {
    warning("'SERVICE_NAME' column not found in dataframe.")
  }

  return(df)
}
