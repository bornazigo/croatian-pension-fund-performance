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