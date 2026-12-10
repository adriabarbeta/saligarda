# ==============================================================================
# 22_val_inversio.R -- Quanta informacio hi ha a la inversio i al vent regional
#
#   El model operatiu no te cap observacio: ha d'endevinar la forca de la
#   inversio a partir de la nuvolositat i el punt de rosada previstos. Amb
#   Tagamanent (turo) i la Garriga (fons de vall) es pot MESURAR, i amb Torre
#   Marimon es pot saber que feia el vent fora de la vall.
#
#   Tres preguntes:
#     1. La inversio mesurada, explica la forca del drenatge?
#     2. Explica els ERRORS del model, o el model ja la dedueix sola?
#     3. Quanta destresa guanyariem si la tinguessim?
#
#   La 3 es hipotetica: son observacions de la mateixa nit i no es poden tenir
#   al vespre, quan s'emet. Serveix per saber quant estem perdent, no per
#   corregir res.
# ==============================================================================
suppressPackageStartupMessages({library(data.table); library(ranger)})
ruta <- grep("--file=", commandArgs(FALSE), value = TRUE)
if (length(ruta)) setwd(dirname(normalizePath(sub("--file=", "", ruta[1]))))

src <- readLines("15_model_operatiu.R")
eval(parse(text = paste(src[1:(grep("^anys_b <- sort", src)[1] - 1L)], collapse = "\n")))

V <- fread("derived/estacions_veines.csv")
D <- merge(d_bot, V, by = "date")
cat(sprintf("nits amb model i estacions veines: %d (%d-%d)\n",
            nrow(D), min(D$any), max(D$any)))

cat("\n=== 1. La inversio explica el drenatge? ===\n")
cat(sprintf("  correlacio inversio ~ u_mati: %+.3f\n", cor(D$inversio, D$u_mati)))
# Compte amb el sentit: inversio = turo - fons de vall. Com MENYS negativa es,
# mes fred hi ha acumulat al fons respecte del turo i mes forta es la inversio.
# El tram mes negatiu es el de gradient normal, sense acumulacio.
D[, tram := cut(inversio, quantile(inversio, 0:5/5), include.lowest = TRUE,
                labels = c("sense inversio", "poca", "mitjana", "forta",
                           "molt forta"))]
print(D[, .(nits = .N, inversio = round(mean(inversio), 1),
            u_mati = round(mean(u_mati), 1)), by = tram][order(tram)])

cat("\n=== 2. Explica els ERRORS del model? ===\n")
ce <- mean(d_bot$u_mati, na.rm = TRUE)
cv <- rbindlist(lapply(sort(unique(D$any)), function(a) {
  tr <- D[any != a]; te <- D[any == a]
  m0 <- ranger(as.formula(paste("u_mati ~", paste(c(EST, OMV), collapse = "+"))),
               tr, num.trees = NUM_TREES, min.node.size = MIN_NODE)
  m1 <- ranger(as.formula(paste("u_mati ~", paste(c(EST, OMV, "inversio",
               "vv_marimon"), collapse = "+"))),
               tr, num.trees = NUM_TREES, min.node.size = MIN_NODE)
  data.table(o = te$u_mati, p0 = predict(m0, te)$predictions,
             p1 = predict(m1, te)$predictions,
             inversio = te$inversio, vv = te$vv_marimon, tram = te$tram)
}))
cv[, res := p0 - o]
cat(sprintf("  correlacio residu ~ inversio   : %+.3f\n", cor(cv$res, cv$inversio)))
cat(sprintf("  correlacio residu ~ vent Marimon: %+.3f\n", cor(cv$res, cv$vv)))
cat("  (residu positiu = el model preveu MES vent del que fa)\n\n")
print(cv[, .(nits = .N, observat = round(mean(o), 1), previst = round(mean(p0), 1),
             biaix = round(mean(res), 2)), by = tram][order(tram)])

cat("\n=== 3. Quanta destresa guanyariem? ===\n")
r2 <- function(o, p) 1 - sum((o - p)^2) / sum((o - mean(o))^2)
cat(sprintf("  nomes model numeric (el d'ara) : R2 = %.3f | RMSE = %.2f\n",
            r2(cv$o, cv$p0), sqrt(mean((cv$o - cv$p0)^2))))
cat(sprintf("  afegint inversio i vent regional: R2 = %.3f | RMSE = %.2f\n",
            r2(cv$o, cv$p1), sqrt(mean((cv$o - cv$p1)^2))))
fwrite(cv, "derived/val_inversio.csv")
