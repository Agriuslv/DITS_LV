# Datu pārbaude: atgriež tabulu ar atrastajām kļūdām un brīdinājumiem

parbaudit_datus <- function(d) {
  zinas <- list()
  pievienot <- function(tabula, t, ok, lauks, teksts, limenis = "kļūda") {
    ok[is.na(ok)] <- FALSE
    if (any(!ok)) {
      id <- if ("koka_nr" %in% names(t)) t$koka_nr else if ("celma_nr" %in% names(t)) t$celma_nr else NA
      zinas[[length(zinas) + 1]] <<- data.frame(
        tabula = tabula, rinda = t$rinda[!ok], pl_id = t$pl_id[!ok], nr = id[!ok],
        lauks = lauks, problema = teksts, limenis = limenis, stringsAsFactors = FALSE)
    }
  }
  diapazons <- function(v, r, ieskaitot_aug = TRUE)
    !is.na(v) & v >= r[1] & (if (ieskaitot_aug) v <= r[2] else v < r[2])
  obligats <- function(tabula, t, lauki)
    for (l in lauki) pievienot(tabula, t, !is.na(t[[l]]), l, "obligāts lauks ir tukšs")

  pl <- d$parauglaukumi; ko <- d$koki; bo <- d$bojajumi; ce <- d$celmi

  # --- Parauglaukumi ---------------------------------------------------------
  obligats("parauglaukumi", pl, c("cirsmas_id", "pl_id", "pl_nr", "koridors", "datums", "meritajs",
                                  "X_koord", "Y_koord", "gnss_prec", "koridora_platums",
                                  "koridora_azimuts"))
  pievienot("parauglaukumi", pl, diapazons(pl$koridora_azimuts, ROBEZAS$lenkis),
            "koridora_azimuts", "azimutam jābūt 0-360")
  pievienot("parauglaukumi", pl, !duplicated(pl$pl_id), "pl_id", "pl_id atkārtojas")
  pievienot("parauglaukumi", pl, !is.na(as.Date(pl$datums, optional = TRUE)),
            "datums", "datums nav formātā GGGG-MM-DD")
  pievienot("parauglaukumi", pl, diapazons(pl$koridora_platums, ROBEZAS$koridora_platums),
            "koridora_platums", "ārpus 2-8 m")
  pievienot("parauglaukumi", pl, diapazons(pl$gnss_prec, ROBEZAS$gnss_prec),
            "gnss_prec", "GNSS precizitāte sliktāka par 5 m", "brīdinājums")
  pievienot("parauglaukumi", pl, diapazons(pl$X_koord, ROBEZAS$X_koord), "X_koord",
            "X_koord nav LKS-92 robežās (290000-780000)")
  pievienot("parauglaukumi", pl, diapazons(pl$Y_koord, ROBEZAS$Y_koord) | diapazons(pl$Y_koord - 6e6, ROBEZAS$Y_koord),
            "Y_koord", "Y_koord nav LKS-92 robežās")

  # --- Koki ------------------------------------------------------------------
  obligats("koki", ko, c("pl_id", "koka_nr", "suga", "D_cm", "stacija", "lenkis", "attalums_m",
                         "vainaga_zudums", "galotne", "nolauzts", "sasverums"))
  pievienot("koki", ko, ko$pl_id %in% pl$pl_id, "pl_id", "parauglaukums nav lapā Parauglaukumi")
  pievienot("koki", ko, !duplicated(paste(ko$pl_id, ko$koka_nr)), "koka_nr", "koka Nr. atkārtojas parauglaukumā")
  pievienot("koki", ko, ko$suga %in% SUGAS, "suga", "nezināms sugas kods")
  pievienot("koki", ko, diapazons(ko$D_cm, ROBEZAS$D_cm), "D_cm", "D ārpus 2-100 cm")
  pievienot("koki", ko, ko$stacija %in% c(1, 2), "stacija", "stacijai jābūt 1 vai 2")
  pievienot("koki", ko, diapazons(ko$lenkis, ROBEZAS$lenkis, FALSE), "lenkis", "azimutam jābūt 0-359")
  pievienot("koki", ko, diapazons(ko$attalums_m, ROBEZAS$attalums_koki), "attalums_m",
            "attālums lielāks par parauglaukuma diagonāli (14,1 m)")
  pievienot("koki", ko, ko$vainaga_zudums %in% VAINAGA_KL, "vainaga_zudums", "klasei jābūt 0-4")
  for (l in c("galotne", "nolauzts", "sasverums"))
    pievienot("koki", ko, ko[[l]] %in% JA_NE, l, "jābūt jā vai nē")

  # koks parauglaukumā pēc koordinātām
  xy <- polars_uz_xy(ko)
  ieksa <- !is.na(xy$x) & xy$x >= 0 & xy$x <= PL_GARUMS & abs(xy$y) <= PL_PUSE
  pievienot("koki", ko, ieksa | is.na(xy$x), "lenkis/attalums_m",
            "pēc leņķa un attāluma koks ir ārpus parauglaukuma 10 × 20 m")

  # --- Bojājumi --------------------------------------------------------------
  if (nrow(bo) > 0) {
    obligats("bojajumi", bo, c("pl_id", "koka_nr", "vieta", "platums_cm", "garums_cm", "dzilums", "celonis"))
    pievienot("bojajumi", bo, paste(bo$pl_id, bo$koka_nr) %in% paste(ko$pl_id, ko$koka_nr),
              "koka_nr", "koks nav lapā Koki")
    pievienot("bojajumi", bo, bo$vieta %in% VIETAS, "vieta", "vieta: stumbrs / sakņu kakls / saknes")
    pievienot("bojajumi", bo, bo$dzilums %in% DZILUMI, "dzilums", "dziļums: miza / koksne")
    pievienot("bojajumi", bo, bo$celonis %in% CELONI, "celonis", "cēlonis: harvesters / forvarders / nav zināms")
    pievienot("bojajumi", bo, diapazons(bo$platums_cm, ROBEZAS$bruce_cm), "platums_cm", "ārpus 0,1-500 cm")
    pievienot("bojajumi", bo, diapazons(bo$garums_cm, ROBEZAS$bruce_cm), "garums_cm", "ārpus 0,1-500 cm")
    pievienot("bojajumi", bo, bo$platums_cm * bo$garums_cm >= 1, "platums_cm/garums_cm",
              "bojājums mazāks par 1 cm² (pēc metodikas neuzskaita)", "brīdinājums")
    virs <- bo$vieta %in% c("stumbrs", "sakņu kakls")
    pievienot("bojajumi", bo, !virs | (!is.na(bo$augstums_no) & !is.na(bo$augstums_lidz)),
              "augstums_no/lidz", "stumbra bojājumam jānorāda augstums no-līdz")
    pievienot("bojajumi", bo, !virs | is.na(bo$augstums_lidz) | bo$augstums_lidz >= bo$augstums_no,
              "augstums_lidz", "augstums līdz mazāks par augstums no")
    pievienot("bojajumi", bo, !virs | is.na(bo$augstums_lidz) | bo$augstums_lidz <= ROBEZAS$augstums_m[2],
              "augstums_lidz", "augstums lielāks par 30 m")
    sak <- bo$vieta %in% "saknes"
    pievienot("bojajumi", bo, !sak | diapazons(bo$att_no_stumbra, ROBEZAS$att_no_stumbra),
              "att_no_stumbra", "sakņu bojājumam attālums no stumbra 0-1 m")
  }

  # --- Celmi -----------------------------------------------------------------
  obligats("celmi", ce, c("pl_id", "celma_nr", "suga", "caurmers_cm", "celma_augstums_cm",
                          "stacija", "lenkis", "attalums_m"))
  pievienot("celmi", ce, ce$pl_id %in% pl$pl_id, "pl_id", "parauglaukums nav lapā Parauglaukumi")
  pievienot("celmi", ce, !duplicated(paste(ce$pl_id, ce$celma_nr)), "celma_nr", "celma Nr. atkārtojas")
  pievienot("celmi", ce, ce$suga %in% SUGAS, "suga", "nezināms sugas kods")
  pievienot("celmi", ce, diapazons(ce$caurmers_cm, ROBEZAS$caurmers_cm), "caurmers_cm", "ārpus 2-150 cm")
  pievienot("celmi", ce, diapazons(ce$celma_augstums_cm, ROBEZAS$celma_augstums_cm),
            "celma_augstums_cm", "ārpus 0-150 cm")
  pievienot("celmi", ce, ce$stacija %in% c(1, 2), "stacija", "stacijai jābūt 1 vai 2")
  pievienot("celmi", ce, diapazons(ce$lenkis, ROBEZAS$lenkis, FALSE), "lenkis", "azimutam jābūt 0-359")
  pievienot("celmi", ce, diapazons(ce$attalums_m, ROBEZAS$attalums_celmi), "attalums_m", "ārpus 0-50 m")
  cxy <- polars_uz_xy(ce)
  josla <- !is.na(cxy$x) & cxy$x >= -CELMU_JOSLA & cxy$x <= PL_GARUMS + CELMU_JOSLA &
           abs(cxy$y) <= PL_PUSE + CELMU_JOSLA
  pievienot("celmi", ce, josla | is.na(cxy$x), "lenkis/attalums_m", "celms ārpus 25 m joslas")

  # --- Kopsavilkums par parauglaukumu ---------------------------------------
  bez_kokiem <- setdiff(pl$pl_id, ko$pl_id)
  if (length(bez_kokiem))
    zinas[[length(zinas) + 1]] <- data.frame(tabula = "parauglaukumi", rinda = NA, pl_id = bez_kokiem,
      nr = NA, lauks = "-", problema = "parauglaukumā nav neviena koka", limenis = "brīdinājums")
  bez_celmiem <- setdiff(pl$pl_id, ce$pl_id)
  if (length(bez_celmiem))
    zinas[[length(zinas) + 1]] <- data.frame(tabula = "parauglaukumi", rinda = NA, pl_id = bez_celmiem,
      nr = NA, lauks = "-", problema = "parauglaukumam nav neviena celma", limenis = "brīdinājums")

  if (!length(zinas))
    return(data.frame(tabula = character(), rinda = integer(), pl_id = character(), nr = numeric(),
                      lauks = character(), problema = character(), limenis = character()))
  r <- do.call(rbind, zinas)
  r[order(r$limenis, r$tabula, r$rinda), ]
}
