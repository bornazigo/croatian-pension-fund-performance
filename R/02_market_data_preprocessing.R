#Analiza uspješnosti mirovinskih fondova u RH
#priprema podataka o tržišnim indeksima i bezrizičnoj stopi

#učitavanje podataka o dioničkom i obvezničkom tržištu
crobextr = read.table("data/CROBEXtr.csv",
                      header = TRUE, sep = ";", dec = ",")

crobistr = read.table("data/CROBIStr.csv",
                      header = TRUE, sep = ";", dec = ",")

#učitavanje podataka o bezrizičnoj stopi
rf = read.table("data/rf_trezorski_zapisi_3m_2015_2026-09.csv",
                header = TRUE, sep = ";", dec = ",")

#pregled prvih nekoliko opažanja

head(crobextr)
head(crobistr)
head(rf)

#provjera broja opažanja i varijabli

dim(crobextr)
dim(crobistr)
dim(rf)

#pregled naziva varijabli

names(crobextr)
names(crobistr)
names(rf)