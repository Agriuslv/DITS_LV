# Koordinātas, ATT, G25, bojājuma pazīmes un analīzes matrica

# Kompasa azimuts (lenkis) un koridora ass azimuts parauglaukuma virzienā (koridora_azimuts)
# -> leņķis no ass (pulksteņrādītāja virzienā) -> lokālās koordinātas.
# x: gar asi no GNSS punkta; y: no ass, pozitīvs pa labi, negatīvs pa kreisi.
# Stacija 2 = mērījums no punkta uz ass pie x = 10 m.
polars_uz_xy <- function(t) {
  az0 <- if (is.null(t$koridora_azimuts)) 0 else t$koridora_azimuts
  a <- ((t$lenkis - az0) %% 360) * pi / 180
  x0 <- ifelse(!is.na(t$stacija) & t$stacija == 2, PL_GARUMS, 0)
  data.frame(x = x0 + t$attalums_m * cos(a), y = t$attalums_m * sin(a))
}

# Celma caurmērs -> D 1,3 m augstumā. Pagaidām D = celma caurmērs (vienkāršojums).
# Šeit var ievietot Latvijas celma-caurmēra vienādojumus pēc sugām un celma augstuma.
celms_uz_D <- function(caurmers_cm, suga, celma_augstums_cm) caurmers_cm

aprekinat_matricu <- function(d) {
  pl <- d$parauglaukumi; ko <- d$koki; bo <- d$bojajumi; ce <- d$celmi

  ko <- cbind(ko, polars_uz_xy(ko))
  ce <- cbind(ce, polars_uz_xy(ce))
  ce$D_izc <- celms_uz_D(ce$caurmers_cm, ce$suga, ce$celma_augstums_cm)
  ce$g_m2  <- pi / 4 * (ce$D_izc / 100)^2

  # tikai koki parauglaukumā
  ko <- ko[!is.na(ko$x) & ko$x >= 0 & ko$x <= PL_GARUMS & abs(ko$y) <= PL_PUSE, ]

  # ATT un G25 katram kokam
  laukums_ha <- pi * G_RADIUSS^2 / 10000
  aprekins <- t(mapply(function(p, x, y) {
    c <- ce[ce$pl_id == p, ]
    if (!nrow(c)) return(c(ATT = NA, G25 = 0, N25 = 0))
    r <- sqrt((x - c$x)^2 + (y - c$y)^2)
    c(ATT = min(r), G25 = sum(c$g_m2[r <= G_RADIUSS]) / laukums_ha,
      N25 = sum(r <= G_RADIUSS) / laukums_ha)
  }, ko$pl_id, ko$x, ko$y))
  ko <- cbind(ko, aprekins)

  # Bojājumi >= 1 cm²
  bo$laukums_cm2 <- bo$platums_cm * bo$garums_cm
  bo <- bo[!is.na(bo$laukums_cm2) & bo$laukums_cm2 >= 1, ]
  key  <- paste(ko$pl_id, ko$koka_nr)
  bkey <- paste(bo$pl_id, bo$koka_nr)
  ko$n_bojajumi   <- as.integer(table(factor(bkey, levels = key)))
  ko$boj_laukums  <- as.numeric(tapply(c(bo$laukums_cm2, rep(0, length(key))),
                                       factor(c(bkey, key), levels = key), sum))
  ko$BOJ_stumbrs  <- as.integer(key %in% bkey[bo$vieta %in% c("stumbrs", "sakņu kakls")])
  ko$BOJ_saknes   <- as.integer(key %in% bkey[bo$vieta %in% "saknes"])
  ko$BOJ_koksne   <- as.integer(key %in% bkey[bo$dzilums %in% "koksne"])
  ko$BOJ_vainags  <- as.integer(ko$vainaga_zudums >= 2 | ko$galotne %in% "jā")  # > 10% vai galotne
  ko$BOJ_nolauzts  <- as.integer(ko$nolauzts %in% "jā")
  ko$BOJ_sasvers  <- as.integer(ko$sasverums %in% "jā")
  ko$BOJ <- as.integer((ko$BOJ_stumbrs + ko$BOJ_saknes + ko$BOJ_vainags +
                        ko$BOJ_nolauzts + ko$BOJ_sasvers) > 0)

  # Attālumi līdz koridoram
  ko <- merge(ko, pl[, c("pl_id", "cirsmas_id", "koridors", "koridora_platums", "datums")], by = "pl_id")
  ko$d_ass  <- abs(ko$y)
  ko$d_mala <- ko$d_ass - ko$koridora_platums / 2
  ko$puse   <- ifelse(ko$y >= 0, "labā", "kreisā")
  ko$skuju  <- as.integer(ko$suga %in% c("P", "E"))

  # Sirén u.c. (2015) prognoze
  ko$p_siren <- plogis(SIREN["b0"] + SIREN["ATT"] * ko$ATT + SIREN["D"] * ko$D_cm + SIREN["G25"] * ko$G25)

  ko$koka_id <- paste(ko$pl_id, ko$koka_nr, sep = "-")
  ko$cirsma_kor <- paste(ko$cirsmas_id, ko$koridors, sep = "-")
  kol <- c("koka_id", "cirsmas_id", "koridors", "cirsma_kor", "pl_id", "koka_nr", "suga", "skuju",
           "D_cm", "x", "y", "puse", "d_ass", "d_mala", "ATT", "G25", "N25",
           "BOJ", "BOJ_stumbrs", "BOJ_saknes", "BOJ_vainags", "BOJ_nolauzts", "BOJ_sasvers",
           "BOJ_koksne", "n_bojajumi", "boj_laukums", "p_siren")
  m <- ko[order(ko$pl_id, ko$koka_nr), kol]
  num <- sapply(m, is.numeric)
  m[num] <- lapply(m[num], round, 3)
  rownames(m) <- NULL
  m
}
