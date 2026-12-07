library(tidyverse)
library(lubridate)
library(openxlsx)

# Import customer master (e.g. *_CUSTOMMASTERRPT.CSV); STB and VC kept as text
cust_master <- read_csv(file.choose(),
                        col_types = cols(Stb = col_character(), Vc = col_character()))

entity_list <- c("MSW021", "MSW059", "MSW053", "MSW114", "MSW116",
                 "MSW119", "MSW121", "MSW122", "MSWSAND")

inactive_cust <- cust_master %>%
  filter(`Entity Code` %in% entity_list,
         `Customer Status` == "I",
         !(is.na(Stb) | Stb == "") | !(is.na(Vc) | Vc == "")) %>%
  mutate(`Last Bill Date` = dmy_hms(`Last Bill Date`, quiet = TRUE),
         `Days Inactive` = as.integer(Sys.Date() - as_date(`Last Bill Date`)),
         .after = `Customer Status`) %>%
  arrange(`Last Bill Date`)

write.xlsx(inactive_cust, "Inactive_Customers_by_Entity.xlsx")
