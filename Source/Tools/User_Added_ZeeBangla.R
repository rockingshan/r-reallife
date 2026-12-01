library(tidyverse)
library(dplyr)

user_hist = read.csv(file.choose(new = F), colClasses = "character") ##user transaction history (USERHISTDTLSRPT)
list_active = read.csv(file.choose(new = F), colClasses = "character") ##list of active customers (LISTOFACTCUST)

####customers where this user added the services (first two columns = customer number, contract number)
zee_bangla = user_hist %>% filter(str_detect(Description, fixed(" Added services : Zee Bangla @ 19"))) %>%
  select(CUSTOMER_NBR = 1, CONTRACT_NUMBER = 2) %>% mutate(SERVICE_NAME = "Zee Bangla @ 19")
zee_sonar = user_hist %>% filter(str_detect(Description, fixed(" Added services : Zee Bangla Sonar @ 10"))) %>%
  select(CUSTOMER_NBR = 1, CONTRACT_NUMBER = 2) %>% mutate(SERVICE_NAME = "Zee Bangla Sonar @ 10")
user_added = bind_rows(zee_bangla, zee_sonar) %>% distinct()

####active services, matched to what the user added
active_sel = list_active %>% select(CUSTOMER_NBR, CONTRACT_NUMBER, SERVICE_NAME, SERVICE_CODE, ENTITY_CODE) %>% distinct()
user_added_active = inner_join(user_added, active_sel, by = c("CUSTOMER_NBR", "CONTRACT_NUMBER", "SERVICE_NAME"))

user_added_active %>% count(SERVICE_NAME) %>% print()
write.csv(user_added_active, "Output/User_Added_ZeeBangla_Active.csv", row.names = F)

####wallet deductions for these services (WALLETSUMLCOBILREP)
wallet = read.csv(file.choose(new = F), colClasses = "character")
wallet_sel = wallet %>% filter(Service.Name %in% c("Zee Bangla @ 19", "Zee Bangla Sonar @ 10")) %>%
  mutate(Amount.Debit = as.numeric(Amount.Debit)) %>% filter(Amount.Debit > 0) %>%
  select(CUSTOMER_NBR = Customer.Nbr, CONTRACT_NUMBER = Contract.Number, SERVICE_NAME = Service.Name,
         Plan.Details, Amount.Debit, Transaction.Date, Bill.Charge.Start.Date, Bill.Charge.End.Date)
wallet_matched = inner_join(user_added_active, wallet_sel, by = c("CUSTOMER_NBR", "CONTRACT_NUMBER", "SERVICE_NAME"))
entity_debit = wallet_matched %>% group_by(ENTITY_CODE) %>%
  summarise(Customer.Count = n_distinct(CUSTOMER_NBR), Total.Amount.Debit = sum(Amount.Debit)) %>%
  arrange(desc(Total.Amount.Debit))

entity_debit %>% print()
openxlsx::write.xlsx(list(Wallet_Matched = wallet_matched, Entity_Debit = entity_debit),
                     "Output/User_Added_ZeeBangla_Wallet.xlsx")
