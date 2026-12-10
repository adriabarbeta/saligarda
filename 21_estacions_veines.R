# ==============================================================================
# 21_estacions_veines.R -- Tagamanent (VX) i Torre Marimon (X9) de la XEMA
#
#   Cap de les dues es al fons del Congost, de manera que cap no mesura la
#   Saligarda. Serveixen per a una altra cosa:
#
#   VX, Tagamanent, al turo (uns 1.055 m). Restant la seva temperatura de la
#   de la Garriga (265 m) s'obte la FORCA DE LA INVERSIO, que es el motor del
#   drenatge: l'aire fred acumulat al fons es el que baixa. El model operatiu
#   l'ha d'endevinar indirectament a partir de la nuvolositat i el punt de
#   rosada, i aqui es pot mesurar.
#
#   X9, Torre Marimon (Caldes de Montbui, uns 200 m). Es a la plana del Valles,
#   fora de la vall. El seu vent a 10 m diu que fa FORA del Congost, cosa que
#   permet distingir un drenatge local d'un episodi de vent regional.
#
#   Compte amb dues coses de les dades de la XEMA:
#     - les dates van en format de 12 hores amb AM/PM;
#     - les marques de temps son UTC, com la resta del projecte.
#
#   Les dues series van del 2009 al 2024: se solapen amb l'entrenament del
#   model (2013-2023) pero NO arriben als pronostics publicats, que comencen
#   el setembre del 2026.
#
#   Sortida: derived/estacions_veines.csv (una fila per nit)
# ==============================================================================
suppressMessages(library(data.table))
ruta <- grep("--file=", commandArgs(FALSE), value = TRUE)
if (length(ruta)) setwd(dirname(normalizePath(sub("--file=", "", ruta[1]))))

FITXER <- "Dades_meteorol_giques_de_la_XEMA.csv"
VARS <- c("32" = "T", "33" = "HR", "30" = "vv10", "31" = "dv10")

cat("llegint", FITXER, "...\n")
x <- fread(FITXER, select = c("CODI_ESTACIO", "CODI_VARIABLE", "DATA_LECTURA",
                              "VALOR_LECTURA", "CODI_ESTAT"))
cat(sprintf("  %s files\n", format(nrow(x), big.mark = ".")))

x <- x[CODI_ESTACIO %in% c("VX", "X9") & CODI_VARIABLE %in% names(VARS) &
       CODI_ESTAT == "V"]
x[, var := VARS[as.character(CODI_VARIABLE)]]
# %p (AM/PM) depen de la configuracio regional: amb la catalana, R espera
# "a. m." i no reconeix "AM", de manera que totes les dates sortien NA.
vell <- Sys.getlocale("LC_TIME")
Sys.setlocale("LC_TIME", "C")
x[, datetime := as.POSIXct(DATA_LECTURA, format = "%d/%m/%Y %I:%M:%S %p", tz = "UTC")]
Sys.setlocale("LC_TIME", vell)
if (anyNA(x$datetime)) {
  cat("exemples de dates no llegides:\n")
  print(head(x[is.na(datetime), DATA_LECTURA], 3))
  stop(sprintf("%d dates no s'han pogut llegir", sum(is.na(x$datetime))))
}

w <- dcast(x, CODI_ESTACIO + datetime ~ var, value.var = "VALOR_LECTURA",
           fun.aggregate = mean)
w[, h_loc := as.integer(format(datetime, tz = "Europe/Madrid", format = "%H"))]
w[, d_loc := as.IDate(format(datetime, tz = "Europe/Madrid", format = "%Y-%m-%d"))]
# la finestra de nit travessa la mitjanit: el vespre compta per a la nit seguent
w[, nit := d_loc + fifelse(h_loc >= 21, 1L, 0L)]

nit_vx <- w[CODI_ESTACIO == "VX" & (h_loc >= 21 | h_loc < 6),
            .(t_taga = mean(T, na.rm = TRUE), hr_taga = mean(HR, na.rm = TRUE),
              n_vx = sum(!is.na(T))),
            by = .(date = nit)][n_vx >= 6][, n_vx := NULL]
# Finestra del VESPRE (18-21 local), la unica que acaba abans no comenci la
# nit i, per tant, la unica que algun dia podria servir per pronosticar.
# S'assigna a la nit que ve tot seguit.
w[, vespre := d_loc + 1L]
ves_vx <- w[CODI_ESTACIO == "VX" & h_loc >= 18 & h_loc < 21,
            .(t_taga_v = mean(T, na.rm = TRUE), hr_taga_v = mean(HR, na.rm = TRUE),
              n = sum(!is.na(T))), by = .(date = vespre)][n >= 2][, n := NULL]
nit_x9 <- w[CODI_ESTACIO == "X9" & (h_loc >= 21 | h_loc < 6),
            .(t_marimon = mean(T, na.rm = TRUE),
              vv_marimon = mean(vv10, na.rm = TRUE), n_x9 = sum(!is.na(vv10))),
            by = .(date = nit)][n_x9 >= 6][, n_x9 := NULL]

# la Garriga, mateixa finestra
g <- fread("derived/garriga_treball.csv")
g[, datetime := as.POSIXct(datetime, tz = "UTC")]
g[, h_loc := as.integer(format(datetime, tz = "Europe/Madrid", format = "%H"))]
g[, d_loc := as.IDate(format(datetime, tz = "Europe/Madrid", format = "%Y-%m-%d"))]
g[, nit := d_loc + fifelse(h_loc >= 21, 1L, 0L)]
nit_g <- g[(h_loc >= 21 | h_loc < 6) & !is.na(temp_out),
           .(t_garriga = mean(temp_out), hr_garriga = mean(out_hum, na.rm = TRUE),
             n_g = .N), by = .(date = nit)][n_g >= 72][, n_g := NULL]

ves_g <- g[h_loc >= 18 & h_loc < 21 & !is.na(temp_out),
           .(t_garriga_v = mean(temp_out), hr_garriga_v = mean(out_hum, na.rm = TRUE),
             n = .N), by = .(date = d_loc + 1L)][n >= 24][, n := NULL]
d <- Reduce(function(a, b) merge(a, b, by = "date"),
            list(nit_g, nit_vx, nit_x9, ves_vx, ves_g))
# positiu = el turo es mes CALID que el fons: hi ha inversio
d[, inversio   := t_taga - t_garriga]
d[, inversio_v := t_taga_v - t_garriga_v]      # la mateixa, al vespre
# Contrast d'humitat: una nit de boira el fons esta saturat i el turo queda
# per damunt del mar de nuvols, sec. Positiu = fons mes humit que el turo.
d[, contrast_hr   := hr_garriga - hr_taga]
d[, contrast_hr_v := hr_garriga_v - hr_taga_v]
setorder(d, date)
fwrite(d, "derived/estacions_veines.csv")

cat(sprintf("\nnits amb les tres estacions: %d (%s a %s)\n", nrow(d),
            format(min(d$date)), format(max(d$date))))
cat(sprintf("inversio (turo - fons de vall): mitjana %+.2f C | p10 %+.1f | p90 %+.1f\n",
            mean(d$inversio), quantile(d$inversio, .1), quantile(d$inversio, .9)))
cat(sprintf("nits amb inversio (> 0 C): %.1f %%\n", 100 * mean(d$inversio > 0)))
cat("-> derived/estacions_veines.csv\n")
