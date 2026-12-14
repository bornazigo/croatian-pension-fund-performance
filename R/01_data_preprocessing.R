#Analiza uspješnosti mirovinskih fondova u RH
#Priprema podataka Erste fondova kategorija A, B i C

#učitavanje podataka
#datoteke nemaju zaglavlje, stupci su odvojeni točkom sa zarezom, a decimalni separator je zarez.

erste_A = read.table("data/erste_mirovinski_A.csv",
                     header = FALSE, sep = ";", dec = ",")

erste_B = read.table("data/erste_mirovinski_B.csv",
                     header = FALSE, sep = ";", dec = ",")

erste_C = read.table("data/erste_mirovinski_C.csv",
                     header = FALSE, sep = ";", dec = ",")

#pregled prvih nekoliko opažanja svakog fonda

head(erste_A)
head(erste_B)
head(erste_C)

#provjera broja opažanja i varijabli

dim(erste_A)
dim(erste_B)
dim(erste_C)

#odabir relevantnih varijabli za izračun povrata potrebni su mi samo datum i vrijednost obračunske jedinice (VOJ)

erste_A = erste_A[, c(1,2)]
erste_B = erste_B[, c(1,2)]
erste_C = erste_C[, c(1,2)]

#preimenujem stupce radi lakšeg pristupa podatcima

names(erste_A) = c("Date", "VOJ")
names(erste_B) = c("Date", "VOJ")
names(erste_C) = c("Date", "VOJ")

#provjeravam jesu li zadržani odgovarajući stupci

head(erste_A)
head(erste_B)
head(erste_C)

dim(erste_A)
dim(erste_B)
dim(erste_C)

#provjera tipova podataka prije izračuna povrata; provjeravam jesu li vrijednosti učitane kao numeričke varijable

class(erste_A$Date)
class(erste_A$VOJ)

class(erste_B$Date)
class(erste_B$VOJ)

class(erste_C$Date)
class(erste_C$VOJ)

#provjera nedostajućih vrijednosti, provjeravam nedostaju li datumi ili vrijednosti u učitanim podacima

sum(is.na(erste_A$Date))
sum(is.na(erste_A$VOJ))

sum(is.na(erste_B$Date))
sum(is.na(erste_B$VOJ))

sum(is.na(erste_C$Date))
sum(is.na(erste_C$VOJ))

#provjera ponavljanja datuma, svaki datum trebao bi se pojaviti samo jednom unutar podataka pojedinog fonda

sum(table(erste_A$Date) > 1)
sum(table(erste_B$Date) > 1)
sum(table(erste_C$Date) > 1)

#provjera vremenskog raspona podataka, određujem prvi i posljednji datum za svaki fond

min(erste_A$Date)
max(erste_A$Date)

min(erste_B$Date)
max(erste_B$Date)

min(erste_C$Date)
max(erste_C$Date)

#osnovni pregled vrijednosti

summary(erste_A$VOJ)
summary(erste_B$VOJ)
summary(erste_C$VOJ)

#provjera kronološkog redoslijeda podataka

n_A = nrow(erste_A)
n_B = nrow(erste_B)
n_C = nrow(erste_C)

sum(erste_A$Date[1:(n_A-1)] < erste_A$Date[2:n_A])
sum(erste_B$Date[1:(n_B-1)] < erste_B$Date[2:n_B])
sum(erste_C$Date[1:(n_C-1)] < erste_C$Date[2:n_C])

#provjera vrijednosti neposredno prije i nakon uvođenja eura

transition_dates = c("2022-12-29", "2022-12-30",
                     "2022-12-31", "2023-01-01",
                     "2023-01-02", "2023-01-03",
                     "2023-01-04")

erste_A[erste_A$Date %in% transition_dates, ]
erste_B[erste_B$Date %in% transition_dates, ]
erste_C[erste_C$Date %in% transition_dates, ]

#promjena datuma od najstarijeg prema najnovijem datumu

erste_A = erste_A[n_A:1, ]
erste_B = erste_B[n_B:1, ]
erste_C = erste_C[n_C:1, ]

#provjera novog redoslijeda opažanja

head(erste_A)
head(erste_B)
head(erste_C)

sum(erste_A$Date[1:(n_A-1)] > erste_A$Date[2:n_A])
sum(erste_B$Date[1:(n_B-1)] > erste_B$Date[2:n_B])
sum(erste_C$Date[1:(n_C-1)] > erste_C$Date[2:n_C])

#utvrđivanje datuma za koje postoje opažanja svih triju kategorija fondova

common_dates = erste_A$Date[
  erste_A$Date %in% erste_B$Date &
    erste_A$Date %in% erste_C$Date
]

#broj zajedničkih datuma i njihov raspon

length(common_dates)
min(common_dates)
max(common_dates)

#pretvaranje tekstualnih zapisa u datume s funkcijom

erste_A$Date = as.Date(erste_A$Date)
erste_B$Date = as.Date(erste_B$Date)
erste_C$Date = as.Date(erste_C$Date)

#određivanje vremenskih razmaka između

table(diff(erste_A$Date))
table(diff(erste_B$Date))
table(diff(erste_C$Date))

#određivanje datuma kojima prethodi višednevni vremenski razmak (vjerojatno vikendi)

gap_A = diff(erste_A$Date)

missing_dates_A = erste_A$Date[2:n_A][gap_A > 1]

head(missing_dates_A, 20)
min(missing_dates_A)
max(missing_dates_A)

#generiranje kalendara za kategorije fondova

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

#spajanje kalendara s podacima.

erste_A_full = merge(calendar_A, erste_A,
                     by = "Date", all.x = TRUE)

erste_B_full = merge(calendar_B, erste_B,
                     by = "Date", all.x = TRUE)

erste_C_full = merge(calendar_C, erste_C,
                     by = "Date", all.x = TRUE)

#određivanje broja nedostajućih vrijednosti
sum(is.na(erste_A_full$VOJ))
sum(is.na(erste_B_full$VOJ))
sum(is.na(erste_C_full$VOJ))

#pretpostavka: nedostajuće vrijednosti VOJ-a zamjenjuju se posljednjom poznatom vrijednošću

for (i in 2:nrow(erste_A_full)) {
  if (is.na(erste_A_full$VOJ[i])) {
    erste_A_full$VOJ[i] = erste_A_full$VOJ[i-1]
  }
}

for (i in 2:nrow(erste_B_full)) {
  if (is.na(erste_B_full$VOJ[i])) {
    erste_B_full$VOJ[i] = erste_B_full$VOJ[i-1]
  }
}

for (i in 2:nrow(erste_C_full)) {
  if (is.na(erste_C_full$VOJ[i])) {
    erste_C_full$VOJ[i] = erste_C_full$VOJ[i-1]
  }
}

#provjera popunjavanja nedostajućih vrijednosti

sum(is.na(erste_A_full$VOJ))
sum(is.na(erste_B_full$VOJ))
sum(is.na(erste_C_full$VOJ))

#provjera dnevne frekvencije

table(diff(erste_A_full$Date))
table(diff(erste_B_full$Date))
table(diff(erste_C_full$Date))