# Datu nolasīšana no Google Sheets vai CSV mapes

skaitlis <- function(v) {
  # pārvērš "12,5" vai 12.5 par skaitli; tukšs -> NA
  if (is.numeric(v)) return(v)
  v <- gsub("[[:space:]\u00a0]", "", as.character(v))   # tūkstošu atdalītāji
  v[v %in% c("", "NA")] <- NA
  suppressWarnings(as.numeric(gsub(",", ".", v, fixed = TRUE)))
}

teksts <- function(v) {
  v <- trimws(as.character(v))
  v[v %in% c("", "NA")] <- NA
  v
}

nolasit_datus <- function(avots = DATU_AVOTS) {
  if (grepl("^https://docs.google.com/spreadsheets", avots)) {
    if (!requireNamespace("googlesheets4", quietly = TRUE))
      stop("Uzinstalē pakotni: install.packages('googlesheets4')")
    # Pirmo reizi atvērs pārlūku Google pieteikšanās atļaujai.
    # Ja tabula ir koplietota "ikviens ar saiti var skatīt", var lietot googlesheets4::gs4_deauth()
    lasi <- function(lapa) as.data.frame(
      googlesheets4::read_sheet(avots, sheet = lapa, col_types = "c", na = c("", "NA")))
  } else {
    lasi <- function(lapa) {
      f <- file.path(avots, paste0(tolower(lapa), ".csv"))
      read.csv2(f, colClasses = "character", fileEncoding = "UTF-8", na.strings = c("", "NA"))
    }
  }
  d <- lapply(LAPAS, lasi)
  names(d) <- names(LAPAS)
  d <- lapply(d, function(t) {
    t$rinda <- seq_len(nrow(t)) + 1                      # rinda tabulā (ar galveni)
    # "lenkis(azimuts)", "lenkis (azimuts)" u.c. -> "lenkis"
    names(t)[grepl("^lenkis", names(t))] <- "lenkis"
    t
  })
  # koridora_azimuts lapās Koki un Celmi ir tikai aprēķina kolonna; ņem no Parauglaukumi
  for (t in c("koki", "celmi")) d[[t]]$koridora_azimuts <- NULL

  num <- list(
    parauglaukumi = c("pl_nr", "X_koord", "Y_koord", "gnss_prec", "koridora_platums",
                      "koridora_azimuts"),
    koki          = c("koka_nr", "D_cm", "stacija", "lenkis", "attalums_m", "vainaga_zudums"),
    bojajumi      = c("koka_nr", "bojajuma_nr", "augstums_no", "augstums_lidz", "att_no_stumbra",
                      "platums_cm", "garums_cm"),
    celmi         = c("celma_nr", "caurmers_cm", "celma_augstums_cm", "stacija", "lenkis", "attalums_m"))
  for (t in names(d)) {
    for (k in names(d[[t]])) {
      d[[t]][[k]] <- if (k %in% num[[t]]) skaitlis(d[[t]][[k]]) else
                     if (k == "rinda") d[[t]][[k]] else teksts(d[[t]][[k]])
    }
    # tukšās rindas (tikai formulu kolonnas Google Sheets) neņem vērā
    d[[t]] <- d[[t]][!is.na(d[[t]]$pl_id), , drop = FALSE]
  }

  # Leņķi laukā mēra kā kompasa azimutu. Leņķis no koridora ass = azimuts - koridora_azimuts.
  # Ja kolonnas koridora_azimuts nav vispār (vecie dati, piemēra dati), leņķi jau ir no ass.
  if (!"koridora_azimuts" %in% names(d$parauglaukumi)) {
    message("Lapā Parauglaukumi nav kolonnas koridora_azimuts: leņķus uzskata par leņķiem no ass.")
    d$parauglaukumi$koridora_azimuts <- 0
  }
  for (t in c("koki", "celmi")) {
    d[[t]]$koridora_azimuts <- d$parauglaukumi$koridora_azimuts[
      match(d[[t]]$pl_id, d$parauglaukumi$pl_id)]
  }
  d
}
