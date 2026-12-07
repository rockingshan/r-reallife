library(tidyverse)
library(dplyr)

lco_city = "Siliguri" #LCO city to report on, e.g. "Haldia". Leave blank for all cities

inventory = read.csv(file.choose(new = F),colClasses = c(SERIAL_NUMBER="character")) ##inventory file
customer_data = read.csv(file.choose(new = F),colClasses = c(Stb="character",Vc="character")) ##customer master data
lco_mas = read.csv(file.choose(new = F)) #lco master
lco_mas$Lco.Code <- gsub("'","",lco_mas$Lco.Code)
lco_mas <- lco_mas %>% select(Lco.Code,Business.Name,City,Mobile.Phone,Email)
#lcoarea = read.csv(file.choose(new = F))

##Meghbela company stock points: take the actual entity code from the customer number (99950MDCH063 -> MDCH063)
##all other LCOs, and stock not mapped to any customer, keep the report's ENTITY_CODE
company_codes = lco_mas$Lco.Code[grepl("^meghbela",trimws(lco_mas$Business.Name),ignore.case = T) &
                                   !grepl("meghbela multi ?channel",lco_mas$Business.Name,ignore.case = T)]
inventory = inventory %>% 
  mutate(ENTITY_CODE = ifelse(ENTITY_CODE %in% company_codes & !(trimws(CUSTOMER_NBR) %in% c("",NA)),
                              sub("^[0-9]+","",trimws(CUSTOMER_NBR)),ENTITY_CODE))

##city filter
lco_city = trimws(lco_city)
city_suffix = ""
if (lco_city != "") {
  lco_mas = lco_mas %>% filter(tolower(trimws(City)) == tolower(lco_city))
  if (nrow(lco_mas) == 0) stop("No LCO found for city: ",lco_city)
  inventory = inventory %>% filter(ENTITY_CODE %in% lco_mas$Lco.Code)
  city_suffix = paste0("_",gsub("[^A-Za-z0-9]+","_",trimws(lco_mas$City[1])))
}
####work on all area inventory file

cardtype = c('Smart Card','ABV Smart Card','Sumavision SC','Gospell SC','Safeview SC','Nagra Cardless STB','Conax SC')
boxtype = c('MYBOX S427 SFVW','AGGRRESSIVE 5197','AGGRESSIVE 7C02 HD','SMT 3715 HD','AGGRESSIVE 5043 HD','Safeview STB','SMT 3281','ABV STB','SMT 3202','GOSPELL HD 7601U',
            'GOSPELL HD L316','GOSPELL K925','Gospell STB','GOSPELL SK9501','MYBOX H424 HD','MYBOX S427','Aggressive 3711 HD ABV','OVT HD 7C02','D LINK M4','JIUZHOU DTM 7C02 HD',
            'Aggressive 7611 HD','Aggressive 7649 HD ABV','Aggressive 7613 HD ABV','Aggressive 7629','OVT MPEG4 5C35','Nagra Cardless STB')
inventory_all = inventory %>% filter(!(ITEM_DESCR %in% cardtype)) %>% 
  select(SERIAL_NUMBER,TYPE,ITEM_CODE,ITEM_DESCR,LOCATION_DESCR,ENTITY_CODE,CUSTOMER_NBR) %>% unique()

cust_sel = customer_data %>% select(Customer.Number,Created.Date,Customer.Status) %>% unique()
inv_cust_data = merge(inventory_all,cust_sel, by.x = "CUSTOMER_NBR",by.y = "Customer.Number", all.x = T)  
inv_cust_data[inv_cust_data == ""] <- NA
inv_cust_data$Customer.Status <- as.character(inv_cust_data$Customer.Status)
inv_cust_data$Customer.Status <- gsub("A","Active",inv_cust_data$Customer.Status)
inv_cust_data$Customer.Status <- gsub("I","Inactive",inv_cust_data$Customer.Status)
inv_cust_data$Customer.Status <- gsub("N","In LCO Store",inv_cust_data$Customer.Status)
inv_cust_data$Customer.Status[is.na(inv_cust_data$Customer.Status)] <- 'In LCO Store'
inv_cust_pivot = inv_cust_data %>% group_by(ENTITY_CODE,Customer.Status) %>% summarise(STB.Count = n()) %>%
  pivot_wider(names_from = Customer.Status,values_from = STB.Count)
inv_cust_pivot[is.na(inv_cust_pivot)] <- 0
inv_cust_pivot = inv_cust_pivot %>% mutate(Total = rowSums(across(where(is.numeric))))
inv_cust_pivot = merge(inv_cust_pivot,lco_mas, by.x = 'ENTITY_CODE',by.y = 'Lco.Code')
##grand total row at the bottom (count columns only, not mobile number etc.)
count_cols = setdiff(names(inv_cust_pivot),c("ENTITY_CODE",names(lco_mas)))
inv_cust_pivot = bind_rows(inv_cust_pivot,
                           data.frame(ENTITY_CODE = "TOTAL",as.list(colSums(inv_cust_pivot[count_cols])),check.names = F))
write.csv(inv_cust_pivot,paste0("Output/inv_cust_pivot_1",city_suffix,".csv"),row.names = F)
inv_cust_model_pv = inv_cust_data %>% group_by(ENTITY_CODE,ITEM_DESCR,Customer.Status) %>% summarise(STB.Count = n()) %>%
  pivot_wider(names_from = Customer.Status,values_from = STB.Count)
inv_cust_model_pv[is.na(inv_cust_model_pv)] <- 0
inv_cust_model_pv = inv_cust_model_pv %>% mutate(Total = rowSums(across(where(is.numeric))))
inv_cust_model_pv = merge(inv_cust_model_pv,lco_mas, by.x = 'ENTITY_CODE',by.y = 'Lco.Code')
write.csv(inv_cust_model_pv,paste0("Output/inv_cust_piMODELWISE",city_suffix,".csv"),row.names = F)

##find serial numbers for selected ENTITY_CODE|ITEM_DESCR combos
lco_item_stb = trimws(readLines("~/Downloads/lco_item_stb.csv")) #no header, one combo per line
lco_item_stb = lco_item_stb[lco_item_stb != ""]
inv_cust_map = inv_cust_data %>% mutate(Combo = paste(ENTITY_CODE,ITEM_DESCR,sep = "|")) %>%
  filter(Combo %in% lco_item_stb) %>% select(-Combo)
cust_stb = customer_data %>% select(Customer.Number,First.Name,Last.Name,Stb,Vc,Mobile) %>%
  mutate(Stb = trimws(Stb)) %>% filter(Stb != "") %>% unique()
inv_cust_map = merge(inv_cust_map,cust_stb, by.x = "SERIAL_NUMBER",by.y = "Stb", all.x = T)
write.csv(inv_cust_map,paste0("Output/lco_item_stb_serials",city_suffix,".csv"),row.names = F)


##find customers with one hardware
inv_partial = inventory %>% group_by(CUSTOMER_NBR) %>% summarise(Hardware.Count = n())
inv_partial = inv_partial %>% filter(Hardware.Count == 1)
inv_partial = inv_partial %>% ungroup()
inv_partial_dtls = merge(inventory,inv_partial,all.x = F,all.y = T)
write.csv(inv_partial_dtls,paste0("Single_hardware",city_suffix,".csv"),row.names = F)

##find one lco inactive data
lcoinv = inventory_all %>% filter(ENTITY_CODE == "MDCH106")
lcocust = merge(lcoinv,cust_sel, by.x = "CUSTOMER_NBR",by.y = "Customer.Number", all.x = T)
lcocust[lcocust == ""] <- NA
lcocust$Customer.Status <- as.character(lcocust$Customer.Status)
lcocust$Customer.Status <- gsub("A","Active",lcocust$Customer.Status)
lcocust$Customer.Status <- gsub("I","Inactive",lcocust$Customer.Status)
lcocust$Customer.Status <- gsub("N","Inactive",lcocust$Customer.Status)
lcocust$Customer.Status[is.na(lcocust$Customer.Status)] <- 'In LCO Store'




###HISTORICAL STOCK DETAILS###
inventory = read.csv(file.choose(new = F),colClasses = c(SERIAL_NUMBER="character")) ##inventory file
ACTIVE_INACTIVE_REPORT = read.csv(file.choose(new = F))
