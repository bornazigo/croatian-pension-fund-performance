
# Analiza uspješnosti mirovinskih fondova u RH
# Priprema podataka Erste fondova kategorija A, B i C


#učitavanje podataka
erste_A = read.table("data/erste_mirovinski_A.csv",
                     header = FALSE, sep = ";", dec = ",")

erste_B = read.table("data/erste_mirovinski_B.csv",
                     header = FALSE, sep = ";", dec = ",")

erste_C = read.table("data/erste_mirovinski_C.csv",
                     header = FALSE, sep = ";", dec = ",")


#odabirem relevantne varijable, tj. za izračun povrata koristimo datum i vrijednost obračunske jedinice (VOJ)

erste_A = erste_A[, c(1,2)]
erste_B = erste_B[, c(1,2)]
erste_C = erste_C[, c(1,2)]

names(erste_A) = c("Date", "VOJ")
names(erste_B) = c("Date", "VOJ")
names(erste_C) = c("Date", "VOJ")

#pretvaram tekstulani zapis u tip Date

erste_A$Date = as.Date(erste_A$Date)
erste_B$Date = as.Date(erste_B$Date)
erste_C$Date = as.Date(erste_C$Date)

#provjera tipova numeričkih varijabli:

class(erste_A$VOJ)
class(erste_B$VOJ)
class(erste_C$VOJ)

#provjera nedostajućih vrijednosti:

sum(is.na(erste_A$Date))
sum(is.na(erste_A$VOJ))

sum(is.na(erste_B$Date))
sum(is.na(erste_B$VOJ))

sum(is.na(erste_C$Date))
sum(is.na(erste_C$VOJ))

#provjera ponavljanja datuma

sum(table(erste_A$Date) > 1)
sum(table(erste_B$Date) > 1)
sum(table(erste_C$Date) > 1)

#pregled vremenskog raspona podataka

min(erste_A$Date)
max(erste_A$Date)

min(erste_B$Date)
max(erste_B$Date)

min(erste_C$Date)
max(erste_C$Date)


#kronološko sortiranje podataka

n_A = nrow(erste_A)
n_B = nrow(erste_B)
n_C = nrow(erste_C)

#provjera originalnog redoslijeda 

sum(erste_A$Date[1:(n_A-1)] < erste_A$Date[2:n_A])
sum(erste_B$Date[1:(n_B-1)] < erste_B$Date[2:n_B])
sum(erste_C$Date[1:(n_C-1)] < erste_C$Date[2:n_C])

#uređivanje od najstarijeg prema najnovijem datumu

erste_A = erste_A[n_A:1, ]
erste_B = erste_B[n_B:1, ]
erste_C = erste_C[n_C:1, ]

#provjera vremenskih razmaka između opažanja

table(diff(erste_A$Date))
table(diff(erste_B$Date))
table(diff(erste_C$Date))


#usklađivanje valuta
#pretpostavka:
# vrijednosti VOJ-a prije 1.1.2023. izražene su u kunama,  a nakon uvođenja eura izražene su u eurima

conversion_date = as.Date("2023-01-01")
exchange_rate = 7.53450

#zadržavanje izvornih vrijednosti i stvaranje zasebnih varijabli za vrijednosti izražene u eurima

erste_A$VOJ_EUR = erste_A$VOJ
erste_B$VOJ_EUR = erste_B$VOJ
erste_C$VOJ_EUR = erste_C$VOJ

#konverzija vrijednosti prije uvođenja eura

erste_A$VOJ_EUR[erste_A$Date < conversion_date] =
  erste_A$VOJ[erste_A$Date < conversion_date] / exchange_rate

erste_B$VOJ_EUR[erste_B$Date < conversion_date] =
  erste_B$VOJ[erste_B$Date < conversion_date] / exchange_rate

erste_C$VOJ_EUR[erste_C$Date < conversion_date] =
  erste_C$VOJ[erste_C$Date < conversion_date] / exchange_rate

#provjera vrijednosti neposredno prije i nakon uvođenja eura

transition_dates = as.Date(c("2022-12-31", "2023-01-01"))

erste_A[erste_A$Date %in% transition_dates, ]
erste_B[erste_B$Date %in% transition_dates, ]
erste_C[erste_C$Date %in% transition_dates, ]

#generiranje  kalendara fondova

calendar_A = data.frame(
  Date = seq(min(erste_A$Date),
             max(erste_A$Date), by = "day")
)

calendar_B = data.frame(
  Date = seq(min(erste_B$Date),
             max(erste_B$Date), by = "day")
)

calendar_C = data.frame(
  Date = seq(min(erste_C$Date),
             max(erste_C$Date), by = "day")
)

#spajanje kalendara s vrijednostima izraženima u eurima

erste_A_full = merge(calendar_A, erste_A[, c(1,3)],
                     by = "Date", all.x = TRUE)

erste_B_full = merge(calendar_B, erste_B[, c(1,3)],
                     by = "Date", all.x = TRUE)

erste_C_full = merge(calendar_C, erste_C[, c(1,3)],
                     by = "Date", all.x = TRUE)

#određivanje broja nedostajućih vrijednosti

sum(is.na(erste_A_full$VOJ_EUR))
sum(is.na(erste_B_full$VOJ_EUR))
sum(is.na(erste_C_full$VOJ_EUR))

#pretpostavka:
#nedostajuće vrijednosti zamjenjuju se posljednjom poznatom vrijednošću obračunske jedinice

for (i in 2:nrow(erste_A_full)) {
  if (is.na(erste_A_full$VOJ_EUR[i])) {
    erste_A_full$VOJ_EUR[i] = erste_A_full$VOJ_EUR[i-1]
  }
}

for (i in 2:nrow(erste_B_full)) {
  if (is.na(erste_B_full$VOJ_EUR[i])) {
    erste_B_full$VOJ_EUR[i] = erste_B_full$VOJ_EUR[i-1]
  }
}

for (i in 2:nrow(erste_C_full)) {
  if (is.na(erste_C_full$VOJ_EUR[i])) {
    erste_C_full$VOJ_EUR[i] = erste_C_full$VOJ_EUR[i-1]
  }
}

#dnevni povrat računa se kao relativna promjena vrijednosti obračunske jedinice u odnosu na prethodni dan

n_A_full = nrow(erste_A_full)
n_B_full = nrow(erste_B_full)
n_C_full = nrow(erste_C_full)

erste_A_full$Rp_A = c(
  NA,
  diff(erste_A_full$VOJ_EUR) /
    erste_A_full$VOJ_EUR[1:(n_A_full-1)]
)

erste_B_full$Rp_B = c(
  NA,
  diff(erste_B_full$VOJ_EUR) /
    erste_B_full$VOJ_EUR[1:(n_B_full-1)]
)

erste_C_full$Rp_C = c(
  NA,
  diff(erste_C_full$VOJ_EUR) /
    erste_C_full$VOJ_EUR[1:(n_C_full-1)]
)


#provjera dimenzija.

dim(erste_A_full)
dim(erste_B_full)
dim(erste_C_full)

#provjera nedostajućih vrijednosti.

sum(is.na(erste_A_full$VOJ_EUR))
sum(is.na(erste_B_full$VOJ_EUR))
sum(is.na(erste_C_full$VOJ_EUR))

#provjera nedostajućih povrata (prvo opažanje nema prethodnu vrijednost)

sum(is.na(erste_A_full$Rp_A))
sum(is.na(erste_B_full$Rp_B))
sum(is.na(erste_C_full$Rp_C))

#provjera dnevne frekvencije opažanja

table(diff(erste_A_full$Date))
table(diff(erste_B_full$Date))
table(diff(erste_C_full$Date))

#provjera očuvanosti konvertiranih izvornih vrijednosti

sum(erste_A_full$VOJ_EUR[
  erste_A_full$Date %in% erste_A$Date
] != erste_A$VOJ_EUR)

sum(erste_B_full$VOJ_EUR[
  erste_B_full$Date %in% erste_B$Date
] != erste_B$VOJ_EUR)

sum(erste_C_full$VOJ_EUR[
  erste_C_full$Date %in% erste_C$Date
] != erste_C$VOJ_EUR)

#završni pregled obrađenih podataka

summary(erste_A_full$Rp_A)
summary(erste_B_full$Rp_B)
summary(erste_C_full$Rp_C)
