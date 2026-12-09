# Konfigurācija: datu avots, lapu nosaukumi, pieļaujamās vērtības
# Metodika: pēc Sirén, Hyvönen, Surakka (2015) Croat. J. For. Eng. 36(1): 33-42

# Datu avots: Google Sheets saite VAI mape ar CSV failiem
DATU_AVOTS <- "https://docs.google.com/spreadsheets/d/1B4uYZ2wxVbigK8QS9iSwerZbBMvp_GEEu4z59-MvShM/edit"
# DATU_AVOTS <- "data/piemers"        # piemēra dati bez interneta

# Lapu (tabulu) nosaukumi Google Sheets dokumentā un CSV failu nosaukumi
LAPAS <- c(parauglaukumi = "Parauglaukumi",
           koki          = "Koki",
           bojajumi      = "Bojajumi",
           celmi         = "Celmi")

# Parauglaukums: 10 m gar asi (x 0..10), 10 m uz katru pusi (y -10..10)
PL_GARUMS  <- 10
PL_PUSE    <- 10
CELMU_JOSLA <- 25      # m ap parauglaukumu (Sirén u.c. 2015: G 25 m rādiusā)
G_RADIUSS   <- 25      # m

# Pieļaujamās vērtības
SUGAS       <- c("P", "E", "B", "A", "M", "Ba", "O", "Os", "L", "K", "C")
VIETAS      <- c("stumbrs", "sakņu kakls", "saknes")
DZILUMI     <- c("miza", "koksne")
CELONI      <- c("harvesters", "forvarders", "nav zināms")
JA_NE       <- c("jā", "nē")
VAINAGA_KL  <- 0:4     # 0; 1 = 1-10%; 2 = 11-25%; 3 = 26-50%; 4 = >50%

ROBEZAS <- list(
  D_cm              = c(2, 100),
  caurmers_cm       = c(2, 150),
  celma_augstums_cm = c(0, 150),
  lenkis            = c(0, 360),     # 0 <= lenkis < 360
  attalums_koki     = c(0, 14.2),    # parauglaukuma tālākais stūris ~14,1 m
  attalums_celmi    = c(0, 50),      # 25 m josla ap parauglaukumu
  koridora_platums  = c(2, 8),
  gnss_prec         = c(0, 5),
  augstums_m        = c(0, 30),
  att_no_stumbra    = c(0, 1),
  bruce_cm          = c(0.1, 500),
  X_koord           = c(290000, 780000),   # LKS-92 TM, austrumi
  Y_koord           = c(160000, 450000)    # LKS-92 TM, ziemeļi (bez 6 000 000)
)

# Sirén u.c. (2015), 3. vienādojums
SIREN <- c(b0 = -0.685, ATT = -0.195, D = -0.040, G25 = 0.117)
