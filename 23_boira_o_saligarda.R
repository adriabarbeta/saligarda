# ==============================================================================
# 23_boira_o_saligarda.R -- Es pot distingir la boira del drenatge?
#
#   La boira i la Saligarda neixen de les mateixes condicions -cel ras, aire
#   quiet, nit llarga- i competeixen: si el drenatge arrenca, ventila la vall i
#   la boira no es forma; si la boira guanya, el drenatge ja no arrenca. El
#   model numeric no pot resoldre una boira de radiacio dins d'una vall de dos
#   quilometres, de manera que el bot no la veu venir (27/10/2026).
#
#   Tagamanent obre una via: una nit de boira el fons esta saturat i el turo
#   queda per damunt del mar de nuvols, sec. El contrast d'humitat entre les
#   dues alcades hauria de ser la signatura.
#
#   La pregunta que decideix si serveix de res NO es si les nits de boira son
#   diferents -ho seran-, sino si ja es veu al VESPRE, abans no comenci la nit.
#   Nomes el vespre arriba a temps per a un pronostic.
# ==============================================================================
suppressPackageStartupMessages({library(data.table); library(ranger); library(pROC)})
ruta <- grep("--file=", commandArgs(FALSE), value = TRUE)
if (length(ruta)) setwd(dirname(normalizePath(sub("--file=", "", ruta[1]))))

src <- readLines("15_model_operatiu.R")
eval(parse(text = paste(src[1:(grep("^anys_b <- sort", src)[1] - 1L)], collapse = "\n")))

# --- boira observada: el sensor de la Davis satura al 98 %, de manera que el
# --- llindar realista de saturacio son 93, no 97
g <- fread("derived/garriga_treball.csv")
g[, datetime := as.POSIXct(datetime, tz = "UTC")]
g[, h_loc := as.integer(format(datetime, tz = "Europe/Madrid", format = "%H"))]
boira <- g[h_loc >= 6 & h_loc < 11 & !is.na(out_hum),
           .(frac93 = mean(out_hum >= 93)), by = .(date = as.IDate(date))]

V <- fread("derived/estacions_veines.csv")
D <- merge(merge(d_bot, V, by = "date"), boira, by = "date")
D[, boira := frac93 >= 0.2]
cat(sprintf("nits: %d | amb boira al mati: %d (%.1f %%)\n",
            nrow(D), sum(D$boira), 100*mean(D$boira)))

mostra <- function(nom, v) {
  a <- D[boira == TRUE, mean(get(v), na.rm = TRUE)]
  b <- D[boira == FALSE, mean(get(v), na.rm = TRUE)]
  s <- suppressMessages(as.numeric(auc(roc(D$boira, D[[v]], quiet = TRUE))))
  cat(sprintf("  %-26s boira %6.1f | sense %6.1f | dif %+6.1f | AUC %.3f\n",
              nom, a, b, a - b, max(s, 1 - s)))
}
cat("\n=== DURANT la nit (no serveix per pronosticar, nomes per entendre) ===\n")
mostra("inversio turo-fons", "inversio")
mostra("contrast HR fons-turo", "contrast_hr")
mostra("HR a la Garriga", "hr_garriga")
mostra("HR a Tagamanent", "hr_taga")
mostra("vent a Torre Marimon", "vv_marimon")

cat("\n=== AL VESPRE (18-21 local), l'unic que arriba a temps ===\n")
mostra("inversio al vespre", "inversio_v")
mostra("contrast HR al vespre", "contrast_hr_v")
mostra("HR a la Garriga al vespre", "hr_garriga_v")
mostra("HR a Tagamanent al vespre", "hr_taga_v")

cat("\n=== Classificador de boira amb nomes el vespre ===\n")
VES <- c("inversio_v", "contrast_hr_v", "hr_garriga_v", "hr_taga_v",
         "t_garriga_v", "t_taga_v")
E <- D[complete.cases(D[, c(VES, OMV), with = FALSE])]
E[, b_f := factor(as.integer(boira), levels = c(0, 1))]
cv <- rbindlist(lapply(sort(unique(E$any)), function(a) {
  tr <- E[any != a]; te <- E[any == a]
  if (tr[, sum(b_f == "1")] < 10) return(NULL)
  f <- function(v) ranger(as.formula(paste("b_f ~", paste(v, collapse = "+"))),
                          tr, num.trees = 500, min.node.size = 5, probability = TRUE)
  data.table(o = as.integer(as.character(te$b_f)),
             p_om  = predict(f(c(EST, OMV)), te)$predictions[, "1"],
             p_ves = predict(f(c(EST, OMV, VES)), te)$predictions[, "1"])
}))
a1 <- suppressMessages(as.numeric(auc(roc(cv$o, cv$p_om,  quiet = TRUE))))
a2 <- suppressMessages(as.numeric(auc(roc(cv$o, cv$p_ves, quiet = TRUE))))
cat(sprintf("  nits avaluades: %d (%d amb boira)\n", nrow(cv), sum(cv$o)))
cat(sprintf("  nomes model numeric      : AUC = %.3f\n", a1))
cat(sprintf("  afegint el vespre mesurat: AUC = %.3f\n", a2))
