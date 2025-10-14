library(readxl)
library(dplyr)


df = read_excel("raw_data/sujet1.xls")

df_clean = df %>% select(salred, CITE2011A)
library(writexl)
write_xlsx(df_clean, "raw_data/sujet1_clean.xlsx")
