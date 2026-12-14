# Analiza uspješnosti mirovinskih fondova u RH
# Priprema tržišnih podataka i bezrizične stope


#učitavanje podataka 
crobextr = read.table("data/CROBEXtr.csv",
                      header = TRUE, sep = ";", dec = ",")

crobistr = read.table("data/CROBIStr.csv",
                      header = TRUE, sep = ";", dec = ",")

rf = read.table("data/rf_trezorski_zapisi_3m_2015_2026-09.csv",
                header = TRUE, sep = ";", dec = ",")


#odabir relevantnih varijabli 
#odabir datuma, zaključnih vrijednosti tržišnih indeksa i dnevne bezrizične stope prema uputama

crobextr = crobextr[, c(4,8)]
crobistr = crobistr[, c(4,8)]
rf = rf[, c(1,4)]

names(crobextr) = c("Date", "Value")
names(crobistr) = c("Date", "Value")
names(rf) = c("Date", "Rf")

#pretvaranje tekstualnih zapisa u datumski tip podataka pomoću funkcije

crobextr$Date = as.Date(crobextr$Date)
crobistr$Date = as.Date(crobistr$Date)
rf$Date = as.Date(rf$Date)


#provjera kvalitete podataka 
#provjera tipova numeričkih varijabli

class(crobextr$Value)
class(crobistr$Value)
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

#pregled vremenskog raspona podataka

min(crobextr$Date)
max(crobextr$Date)

min(crobistr$Date)
max(crobistr$Date)

min(rf$Date)
max(rf$Date)


#kronološko uređivanje podataka

n_m = nrow(crobextr)
n_b = nrow(crobistr)
n_rf = nrow(rf)

#provjera izvornog redoslijeda opažanja

sum(crobextr$Date[1:(n_m-1)] < crobextr$Date[2:n_m])
sum(crobistr$Date[1:(n_b-1)] < crobistr$Date[2:n_b])
sum(rf$Date[1:(n_rf-1)] > rf$Date[2:n_rf])

#uređivanje tržišnih podataka od najstarijeg prema najnovijem datumu

crobextr = crobextr[n_m:1, ]
crobistr = crobistr[n_b:1, ]

#provjera vremenskih razmaka između opažanja

table(diff(crobextr$Date))
table(diff(crobistr$Date))


#popunjavanje nedostajućih kalendarskih dana 
#generiranje potpunih kalendara tržišnih indeksa

calendar_m = data.frame(
  Date = seq(min(crobextr$Date),
             max(crobextr$Date), by = "day")
)

calendar_b = data.frame(
  Date = seq(min(crobistr$Date),
             max(crobistr$Date), by = "day")
)

#spajanje kalendara s izvornim tržišnim podatcima

crobextr_full = merge(calendar_m, crobextr,
                      by = "Date", all.x = TRUE)

crobistr_full = merge(calendar_b, crobistr,
                      by = "Date", all.x = TRUE)

#utvrđivanje broja nedostajućih vrijednosti

sum(is.na(crobextr_full$Value))
sum(is.na(crobistr_full$Value))

#provjera vremenskih razmaka nakon spajanja

table(diff(crobextr_full$Date))
table(diff(crobistr_full$Date))

#zamjena nedostajućih vrijednosti posljednjom poznatom vrijednošću tržišnog indeksa prema uputama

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


#izračun dnevnih tržišnih povrata
#dnevni povrat računa se kao relativna promjena vrijednosti indeksa u odnosu na prethodni dan

n_m_full = nrow(crobextr_full)
n_b_full = nrow(crobistr_full)

crobextr_full$Rm = c(
  NA,
  diff(crobextr_full$Value) /
    crobextr_full$Value[1:(n_m_full-1)]
)

crobistr_full$Rb = c(
  NA,
  diff(crobistr_full$Value) /
    crobistr_full$Value[1:(n_b_full-1)]
)


#vremensko usklađivanje bezrizične stope 
#provjera dostupnosti bezrizične stope za svaki mjesec

expected_months = seq(min(rf$Date),
                      max(rf$Date), by = "month")

length(expected_months)
sum(expected_months %in% rf$Date)

#generiranje dnevnog kalendara i poosljednja dostupna stopa vrijedi tijekom cijelog rujna 2026

calendar_rf = data.frame(
  Date = seq(min(rf$Date),
             as.Date("2026-09-30"), by = "day")
)

rf_full = merge(calendar_rf, rf,
                by = "Date", all.x = TRUE)

#provjera broja nedostajućih vrijednosti i kronološkog redoslijeda.

sum(is.na(rf_full$Rf))
table(diff(rf_full$Date))

#postvljanje dnevne bezrizične stope za svaki kalendarski dan pripadajućeg mjeseca

for (i in 2:nrow(rf_full)) {
  if (is.na(rf_full$Rf[i])) {
    rf_full$Rf[i] = rf_full$Rf[i-1]
  }
}


#završna provjera obrađenih podataka

#provjera dimenzija

dim(crobextr_full)
dim(crobistr_full)
dim(rf_full)

#provjera nedostajućih vrijednosti

sum(is.na(crobextr_full$Value))
sum(is.na(crobistr_full$Value))
sum(is.na(rf_full$Rf))

#provjera nedostajućih povrata
#NAPOMENA - prvo opažanje svakog indeksa nema prethodnu vrijednost

sum(is.na(crobextr_full$Rm))
sum(is.na(crobistr_full$Rb))

#provjera jedinstvenosti datuma

sum(table(crobextr_full$Date) > 1)
sum(table(crobistr_full$Date) > 1)
sum(table(rf_full$Date) > 1)

#provjera dnevne frekvencije opažanja

table(diff(crobextr_full$Date))
table(diff(crobistr_full$Date))
table(diff(rf_full$Date))

#provjera očuvanosti izvornih vrijednosti.

sum(crobextr_full$Value[
  crobextr_full$Date %in% crobextr$Date
] != crobextr$Value)

sum(crobistr_full$Value[
  crobistr_full$Date %in% crobistr$Date
] != crobistr$Value)

sum(rf_full$Rf[
  rf_full$Date %in% rf$Date
] != rf$Rf)

#završni pregled obrađenih podataka

head(crobextr_full)
head(crobistr_full)
head(rf_full)

summary(crobextr_full$Rm)
summary(crobistr_full$Rb)
summary(rf_full$Rf)