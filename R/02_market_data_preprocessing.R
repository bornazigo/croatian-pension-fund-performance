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

#odabir relevantnih varijabli prema uputama

crobextr = crobextr[, c(4,8)]
crobistr = crobistr[, c(4,8)]
rf = rf[, c(1,4)]

#preimenovanje stupaca zbog lakšeg pristupa podatcima

names(crobextr) = c("Date", "Value")
names(crobistr) = c("Date", "Value")
names(rf) = c("Date", "Rf")

#provjera odabranih varijabli

head(crobextr)
head(crobistr)
head(rf)

dim(crobextr)
dim(crobistr)
dim(rf)

#provjera tipova podataka

class(crobextr$Date)
class(crobextr$Value)

class(crobistr$Date)
class(crobistr$Value)

class(rf$Date)
class(rf$Rf)

#provjera nedostajućih vrijednosti

sum(is.na(crobextr$Date))
sum(is.na(crobextr$Value))

sum(is.na(crobistr$Date))
sum(is.na(crobistr$Value))

sum(is.na(rf$Date))
sum(is.na(rf$Rf))

#provjera ponavljanja datuma
sum(table(crobextr$Date) > 1)
sum(table(crobistr$Date) > 1)
sum(table(rf$Date) > 1)

#provjera vremenskog raspona podataka

min(crobextr$Date)
max(crobextr$Date)

min(crobistr$Date)
max(crobistr$Date)

min(rf$Date)
max(rf$Date)

#osnovni pregled numeričkih vrijednosti

summary(crobextr$Value)
summary(crobistr$Value)
summary(rf$Rf)