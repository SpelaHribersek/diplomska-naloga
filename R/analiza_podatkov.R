library(tidyverse)
library(rvest)
library(readxl)
library(stringi)

# Shranim podatke o toplogrednih plinih.

ne_eu <- c("Iceland", "Norway", "Switzerland", "Türkiye")
eu_ime <- "European Union - 27 countries (from 2020)"

toplogredni_plini <- read_excel("podatki/emisije_toplogrednih_plinov.xlsx", 
                                sheet = 2,
                                skip = 8)
toplogredni_plini <- toplogredni_plini %>%
  slice(-c(1,34,35,36)) %>%
  select(-c(3,5,7,9,11,13,15,17,19,21,23,25,27,29,31)) %>%
  mutate(`2010` = as.double(`2010`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "emisije_TGP"
  )
names(toplogredni_plini)[1] <- "Drzava"

toplogredni_plini <- toplogredni_plini %>% filter(!Drzava %in% ne_eu)


# Shranim podatke o BDP.

BDP <- read_excel("podatki/BDP.xlsx",
                  sheet = 4,
                  skip = 8) %>%
  slice(-c(1,30,31,32,33,34,35)) %>%
  select(-c(3,5,7,9,11,13,15,17,19,21,23,25,27,29,31)) %>%
  mutate(`2010` = as.double(`2010`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "BDP"
  )  
names(BDP)[1] <- "Drzava"


# Shranim podatke o prebivalstvu.

prebivalstvo <- read_excel("podatki/prebivalstvo.xlsx",
                           sheet = 2,
                           skip = 9) %>%
  slice(-c(1,30,31,32,33,34,35,36,37,38,39)) %>%
  select(-c(3,5,7,9,11,13,15,17,19,21,23,25,27,29,31)) %>%
  mutate(`2010` = as.double(`2010`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "prebivalstvo"
  )  
names(prebivalstvo)[1] <- "Drzava"

# Shranim podatke o deležu obnovljivih virov.  

obnovljivi_viri <- read_excel("podatki/obnovljivi_viri.xlsx",
                              sheet = 2,
                              skip = 8) %>%
  slice(-c(1,30,31,32)) %>%
  select(-c(3,5,7,9,11,13,15,17,19,21,23,25,27,29,31)) %>%
  mutate(`2010` = as.double(`2010`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "delez_obnovljivih_virov"
  )  
names(obnovljivi_viri)[1] <- "Drzava"


# Shranim podatke o energetski intenzivnosti.

energetska_intenzivnost <- read_excel("podatki/energetska_intenzivnost.xlsx",
                              sheet = 3,
                              skip = 8) %>%
  slice(-c(1,30,31,32)) %>%
  select(-c(3,5,7,9,11,13,15,17,19,21,23,25,27,29,31)) %>%
  mutate(`2010` = as.double(`2010`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "energetska_intenzivnost"
  )  
names(energetska_intenzivnost)[1] <- "Drzava"


# Shranim podatke o deležu urbanega prebivalstva. 
# Ustvarila bom tri tabele: 
# 1. tabela s številom ljudi v mestih (gosto poseljeno območje)
# 2. tabela s številom ljudi v manjših mestih in predmestjih (srednje gosto poseljeno območje)
# 3. tabela s številom ljudi
# OPOMBA: glej omejitve!

tabela1 <- read_excel("podatki/urbano_preb.xlsx",
                      sheet = 3,
                      skip = 12) %>%
  slice(-c(1,30,31,32,33,34,35,36)) %>%
  select(-c(1,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32)) %>%
  mutate(`2010` = as.double(`2010`),
         `2011` = as.double(`2011`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "gosto_preb"
  )  
names(tabela1)[1] <- "Drzava"

tabela2 <- read_excel("podatki/urbano_preb.xlsx",
                      sheet = 4,
                      skip = 12) %>%
  slice(-c(1,30,31,32,33,34,35,36)) %>%
  select(-c(1,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32)) %>%
  mutate(`2010` = as.double(`2010`),
         `2011` = as.double(`2011`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "srednje_preb"
  )  
names(tabela2)[1] <- "Drzava"

tabela3 <- read_excel("podatki/urbano_preb.xlsx",
                      sheet = 2,
                      skip = 12) %>%
  slice(-c(1,30,31,32,33,34,35,36)) %>%
  select(-c(1,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32)) %>%
  mutate(`2010` = as.double(`2010`),
         `2011` = as.double(`2011`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "vse_preb"
  )  
names(tabela3)[1] <- "Drzava"

# Zdaj združim vse tri tabele.  

urbano_preb <- tabela1 %>%
  full_join(tabela2, by = c("Drzava", "Leto")) %>%
  full_join(tabela3, by = c("Drzava", "Leto")) %>%
  mutate(delez_urb_preb = (gosto_preb + srednje_preb) / vse_preb) %>%
  select(c(1,2,6))


# Shranim podatke o deležu predelovalnih dejavnosti / vse dejavnosti.

predelovalne_dejavnosti <- read_excel("podatki/predelovalne_dejavnosti.xlsx",
                                      sheet = 4,
                                      skip = 9) %>%
  slice(-c(1,30,31,32,33,34,35)) %>%
  select(-c(3,5,7,9,11,13,15,17,19,21,23,25,27,29,31)) %>%
  mutate(`2010` = as.double(`2010`)) %>%
  pivot_longer(
    c(2:16),
    names_to = "Leto",
    values_to = "predelovane_dejavnosti"
  )
names(predelovalne_dejavnosti)[1] <- "Drzava"

podatki <- list(
  toplogredni_plini,
  BDP,
  prebivalstvo,
  obnovljivi_viri,
  energetska_intenzivnost,
  urbano_preb,
  predelovalne_dejavnosti) %>%
  reduce(left_join, by = c("Drzava", "Leto")) %>%
  mutate(Leto = as.integer(Leto))


  
  
