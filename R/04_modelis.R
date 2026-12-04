# Modeļi: Sirén u.c. (2015) pārbaude un mūsu loģistiskais jauktais modelis

auc_vertiba <- function(y, p) {
  # AUC bez papildu pakotnēm (Manna-Vitnija statistika)
  ok <- !is.na(y) & !is.na(p); y <- y[ok]; p <- p[ok]
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  if (!n1 || !n0) return(NA)
  (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

modeli <- function(m) {
  cat("\nKoki:", nrow(m), " bojāti:", sum(m$BOJ), sprintf("(%.1f%%)\n", 100 * mean(m$BOJ)))

  # 1. Sirén u.c. (2015) modelis uz mūsu datiem
  cat("Sirén u.c. (2015) modeļa AUC uz mūsu datiem:", round(auc_vertiba(m$BOJ, m$p_siren), 3), "\n")
  klas <- table(noverots = m$BOJ, prognoze = as.integer(m$p_siren >= 0.5))
  print(klas)

  if (!requireNamespace("lme4", quietly = TRUE)) {
    message("Pakotne lme4 nav uzinstalēta: install.packages('lme4')")
    return(invisible(NULL))
  }
  # 2. Mūsu modelis ar Sirén formu; nejaušie efekti: cirsma / koridors
  m1 <- lme4::glmer(BOJ ~ ATT + D_cm + G25 + (1 | cirsmas_id/koridors),
                    family = binomial, data = m)
  print(summary(m1))
  cat("Mūsu modeļa AUC (fiksētā daļa):",
      round(auc_vertiba(m$BOJ, predict(m1, re.form = NA, type = "response")), 3), "\n")

  # 3. Vai attālums līdz koridoram uzlabo modeli?
  m2 <- update(m1, . ~ . + d_mala)
  print(anova(m1, m2))
  invisible(list(m1 = m1, m2 = m2))
}
