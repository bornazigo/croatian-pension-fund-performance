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

#provjera kronološkog slijeda podataka

n_m = nrow(crobextr)
n_b = nrow(crobistr)
n_rf = nrow(rf)

sum(crobextr$Date[1:(n_m-1)] < crobextr$Date[2:n_m])
sum(crobistr$Date[1:(n_b-1)] < crobistr$Date[2:n_b])

sum(rf$Date[1:(n_rf-1)] > rf$Date[2:n_rf])

#promjena redoslijeda od najstarijeg prema najnovijem datumu

crobextr = crobextr[n_m:1, ]
crobistr = crobistr[n_b:1, ]

#provjera novog redoslijeda opažanja

head(crobextr)
head(crobistr)
head(rf)

sum(crobextr$Date[1:(n_m-1)] > crobextr$Date[2:n_m])
sum(crobistr$Date[1:(n_b-1)] > crobistr$Date[2:n_b])

#pretvaranje tekstualnih zapisa datuma u datumski tip podataka za računanja vremenskih razmaka između opažanja

crobextr$Date = as.Date(crobextr$Date)
crobistr$Date = as.Date(crobistr$Date)
rf$Date = as.Date(rf$Date)

#provjera tipova podataka nakon pretvorbe

class(crobextr$Date)
class(crobistr$Date)
class(rf$Date)

#vremenski razmaci između uzastopnih opažanja

table(diff(crobextr$Date))
table(diff(crobistr$Date))

#generiranje svih kalendarskih dana unutar vremenskog raspona pojedinog tržišnog indeksa

calendar_m = seq(min(crobextr$Date),
                 max(crobextr$Date), by = "day")

calendar_b = seq(min(crobistr$Date),
                 max(crobistr$Date), by = "day")

#provjera broja kalendarskih dana

length(calendar_m)
length(calendar_b)

#određivanje broja nedostajućih kalendarskih dana

length(calendar_m) - nrow(crobextr)
length(calendar_b) - nrow(crobistr)

#pretvaranje kalendara u tablice podataka
calendar_m = data.frame(Date = calendar_m)
calendar_b = data.frame(Date = calendar_b)

#spajanje potpunog kalendara s tržišnim podatcima

crobextr_full = merge(calendar_m, crobextr,
                      by = "Date", all.x = TRUE)

crobistr_full = merge(calendar_b, crobistr,
                      by = "Date", all.x = TRUE)

#provjera rezultata spajanja

head(crobextr_full)
head(crobistr_full)

dim(crobextr_full)
dim(crobistr_full)

sum(is.na(crobextr_full$Value))
sum(is.na(crobistr_full$Value))

#provjera kronološkog redoslijeda nakon spajanja

table(diff(crobextr_full$Date))
table(diff(crobistr_full$Date))

#popunjavanje nedostajućih vrijednosti posljednjom poznatom vrijednošću tržišnog indeksa (prema uputama)

for (i in 2:nrow(crobextr_full)) {
  if (is.na(crobextr_full$Value[i])) {
    crobextr_full$Value[i] = crobextr_full$Value[i-1]
  }
}

for (i in 2:nrow(crobistr_full)) {
  if (is.na(crobistr_full$Value[i])) {
    crobistr_full$Value[i] = crobistr_full$Value[i-1]
  }
}

#provjera nedostajućih vrijednosti nakon popunjavanja

sum(is.na(crobextr_full$Value))
sum(is.na(crobistr_full$Value))

#provjera dimenzija obrađenih podataka

dim(crobextr_full)
dim(crobistr_full)

#provjera vremenskih razmaka između opažanja

table(diff(crobextr_full$Date))
table(diff(crobistr_full$Date))

#pregled obrađenih podataka

head(crobextr_full)
head(crobistr_full)

#izračun dnevnih povrata dioničkog i obvezničkog tržišta

n_m_full = nrow(crobextr_full)
n_b_full = nrow(crobistr_full)

crobextr_full$Rm = c(NA,
                     diff(crobextr_full$Value) /
                       crobextr_full$Value[1:(n_m_full-1)])

crobistr_full$Rb = c(NA,
                     diff(crobistr_full$Value) /
                       crobistr_full$Value[1:(n_b_full-1)])

#pregled izračunatih dnevnih povrata

head(crobextr_full)
head(crobistr_full)

#provjera broja nedostajućih povrata

sum(is.na(crobextr_full$Rm))
sum(is.na(crobistr_full$Rb))

#osnovni statistički pregled tržišnih povrata

summary(crobextr_full$Rm)
summary(crobistr_full$Rb)

#dostupni podataci za svaki mjesec unutar vremenskog raspona bezrizične stope

expected_months = seq(min(rf$Date),
                      max(rf$Date), by = "month")

length(expected_months)
sum(expected_months %in% rf$Date)

#generiranje svih kalendarskih dana unutar razdoblja dostupnosti bezrizične stope

calendar_rf = seq(min(rf$Date),
                  as.Date("2026-09-30"), by = "day")

length(calendar_rf)
min(calendar_rf)
max(calendar_rf)

#pretvaranje kalendara u tablicu podataka

calendar_rf = data.frame(Date = calendar_rf)

#spajanje dnevnog kalendara s podatcima o bezrizičnoj stopi

rf_full = merge(calendar_rf, rf,
                by = "Date", all.x = TRUE)

#provjera broja nedostajućih vrijednosti

sum(is.na(rf_full$Rf))

#provjera kronološkog redoslijeda

table(diff(rf_full$Date))

#dodjela dnevne bezrizične stope svim danima mjeseca

for (i in 2:nrow(rf_full)) {
  if (is.na(rf_full$Rf[i])) {
    rf_full$Rf[i] = rf_full$Rf[i-1]
  }
}

#provjera obrađenih podataka

head(rf_full)
dim(rf_full)

sum(is.na(rf_full$Rf))
sum(table(rf_full$Date) > 1)

min(rf_full$Date)
max(rf_full$Date)

table(diff(rf_full$Date))

summary(rf_full$Rf)