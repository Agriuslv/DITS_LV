# Paliekošo koku bojājumi pēc mežizstrādes: datu pārbaude un analīze
# Palaiž no projekta mapes: source("run_analize.R")

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

# Datu avots: Google Sheets saite (R/00_konfig.R) vai CSV mape
avots <- DATU_AVOTS
# avots <- "data/piemers"

dati <- nolasit_datus(avots)
dir.create("rezultati", showWarnings = FALSE)

# 1. Pārbaude
kludas <- parbaudit_datus(dati)
write.csv2(kludas, "rezultati/parbaude.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Pārbaude:", sum(kludas$limenis == "kļūda"), "kļūdas,",
    sum(kludas$limenis == "brīdinājums"), "brīdinājumi -> rezultati/parbaude.csv\n")
if (any(kludas$limenis == "kļūda")) print(head(kludas[kludas$limenis == "kļūda", ], 20))

# 2. Analīzes matrica
m <- aprekinat_matricu(dati)
write.csv2(m, "rezultati/analizes_matrica.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Analīzes matrica:", nrow(m), "koki -> rezultati/analizes_matrica.csv\n")

# 3. Modeļi
rez <- modeli(m)
