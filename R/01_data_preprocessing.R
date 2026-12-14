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