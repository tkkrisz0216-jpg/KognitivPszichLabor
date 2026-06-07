# -- fejlec -- #



# hasznalt fuggvenyek:
library(tidyverse)


# -- beolvasas -- #

# betoltom a EA adatbazis kulonbozo reszeit a dplace-rol:
# a konkret adatok: milyen kulturalis kozosseg / torzs milyen tipusu tulajdonsaga milyen erteket vesz fol
values = read_csv('https://raw.githubusercontent.com/D-PLACE/dplace-data/master/datasets/EA/data.csv')
# a kulturalis kozossegek / torzsek reszletes adatai
societies = read_csv('https://raw.githubusercontent.com/D-PLACE/dplace-data/master/datasets/EA/societies.csv')
# a tulajdonsagok reszletes ismertetoi
variables = read_csv('https://raw.githubusercontent.com/D-PLACE/dplace-data/master/datasets/EA/variables.csv')
# a tulajdonsagok ertekeinek a reszletes ismertetoi
codes = read_csv('https://raw.githubusercontent.com/D-PLACE/dplace-data/master/datasets/EA/codes.csv')

# az, hogy ki hol lakik, egy masik fajlban van.
locations = read_csv('https://raw.githubusercontent.com/D-PLACE/dplace-data/master/legacy/society_locations.csv')




selected <- values %>%
  filter(var_id %in% c("EA033", "EA066", "EA072"))


data_wide <- selected %>%
  select(soc_id, var_id, code) %>%
  pivot_wider(
    names_from = var_id,
    values_from = code
  )


# Társadalomnevek hozzáadása

data_wide <- data_wide %>%
  left_join(
    societies %>% select(id, pref_name_for_society),
    by = c("soc_id" = "id")
  )


# Autoriter vezetés változó létrehozása

data_wide <- data_wide %>%
  mutate(
    authoritarian =
      ifelse(EA072 %in% c(1,2,3,4,5), 1,
             ifelse(EA072 %in% c(6,7), 0, NA))
  )



# Kulturális komplexitás index

data_wide <- data_wide %>%
  mutate(
    z033 = scale(EA033)[,1],
    z066 = scale(EA066)[,1],
    complexity = (z033 + z066) / 2
  )






# ea033 <- values %>%
#   filter(var_id == "EA033") %>%
#   select(soc_id, EA033 = code)
#
# data_wide <- data_wide %>%
#   left_join(
#     ea033,
#     by = "soc_id"
#   )

# ea072 <- values %>%
#   filter(var_id == "EA072") %>%
#   select(soc_id, EA072 = code)
# 
# data_wide <- data_wide %>%
#   left_join(
#     ea072,
#     by = "soc_id"
#   )


# ea066 <- values %>%
#   filter(var_id == "EA066") %>%
#   select(soc_id, EA066 = code)
# 
# data_wide <- data_wide %>%
#   left_join(
#     ea066,
#     by = "soc_id"
#   )


data_wide <- data_wide %>%
  left_join(
    locations %>% select(soc_id, region),
    by = c("soc_id" = "soc_id")
  )



# -- kiirjuk -- #

write_tsv(data_wide, 'data_wide_region.tsv')

