# ==============================================================================
# 19_bot_x.R -- Publica el pronostic diari de Saligarda a X
#
#   El crida pronostic.bat just despres de 16_pronostic.R, que ja ha deixat la
#   prediccio a derived/pronostics.csv.
#
#   DISSENY
#   - Publica la PROBABILITAT, no un si/no. El model esta ben calibrat (el
#     diagrama de fiabilitat cau sobre la diagonal), de manera que un 62% vol
#     dir 62% de debo i el post no pot ser mai "fals".
#   - L'episodi es el tram de 6 a 11 HORA LOCAL amb component vall avall
#     >= 14 km/h: uns 48 dies l'any. Es la finestra que viu la gent, i a
#     l'hivern coincideix amb el maxim del drenatge (10,5-10,7 km/h de mitjana
#     entre les 6 i les 9). L'estudi, en canvi, usa 00-10 UTC.
#   - SENSE ENLLACOS. A X un post amb enllac costa 0,20 $ i un sense, 0,015 $.
#   - Hores en hora local, que es un post public, no un informe tecnic.
#   - No publica dos cops la mateixa nit (ho comprova al registre).
#
#   CREDENCIALS
#   No son al projecte. Han d'anar a un fitxer fora del repositori:
#     C:/Users/<usuari>/.saligarda_x.json
#   amb aquest contingut (les quatre claus de l'app d'X, permis d'escriptura):
#     {"api_key":"...","api_secret":"...",
#      "access_token":"...","access_token_secret":"..."}
#   Si el fitxer no hi es, el script redacta el post i el desa, pero NO envia
#   res i ho diu al log. Aixi es pot deixar programat abans de tenir el compte.
#
#   Us:  Rscript 19_bot_x.R           (envia, si hi ha credencials)
#        Rscript 19_bot_x.R --prova   (mai envia: nomes redacta i mostra)
#        Rscript 19_bot_x.R --prova --p=0.72 --u=14 --wc=-2 --nit=2026-01-15
#          (simula una nit qualsevol per veure com quedaria el post)
# ==============================================================================
suppressMessages({library(data.table); library(jsonlite); library(httr)})

ruta <- grep("--file=", commandArgs(FALSE), value = TRUE)
if (length(ruta)) setwd(dirname(normalizePath(sub("--file=", "", ruta[1]))))
NOMES_PROVA <- "--prova" %in% commandArgs(trailingOnly = TRUE)

FITXER_CREDENCIALS <- file.path(Sys.getenv("USERPROFILE"), ".saligarda_x.json")
REGISTRE <- "derived/posts_x.csv"

# --------------------------------------------------------------- la prediccio
if (!file.exists("derived/pronostics.csv")) stop("no hi ha derived/pronostics.csv")
pr <- fread("derived/pronostics.csv")
p  <- pr[.N]                                     # l'ultima que ha escrit 16_
nit <- as.Date(p$nit)

if (is.null(p$p_bot) || is.na(p$p_bot))
  stop("la prediccio no porta p_bot; cal executar 16_pronostic.R actualitzat")

# --- simulacio, per veure el format d'una nit qualsevol sense esperar-la ------
arg_val <- function(nom) {
  a <- grep(paste0("^--", nom, "="), commandArgs(TRUE), value = TRUE)
  if (length(a)) sub(paste0("^--", nom, "="), "", a[1]) else NULL
}
if (!is.null(v <- arg_val("nit")))  nit <- as.Date(v)
if (!is.null(v <- arg_val("p")))    p$p_bot <- as.numeric(v)
if (!is.null(v <- arg_val("u")))    p$u_mati_pred <- as.numeric(v)
if (!is.null(v <- arg_val("u1")))   p$u_1a_pred <- as.numeric(v)
if (!is.null(v <- arg_val("un")))   p$u_nit_pred <- as.numeric(v)
if (!is.null(v <- arg_val("wc")))   p$wc_min_pred <- as.numeric(v)
for (L in c("8", "11", "14"))
  if (!is.null(v <- arg_val(paste0("p", L)))) p[[paste0("p", L)]] <- as.numeric(v)
SIMULAT <- length(grep("^--(nit|p8|p11|p14|p|u1|u|wc)=", commandArgs(TRUE))) > 0
if (SIMULAT) {
  if (!NOMES_PROVA) stop("la simulacio nomes te sentit amb --prova")
  cat("[SIMULACIO: valors forcats des de la linia d'ordres]\n")
  # hores tipiques de l'estacio simulada
  cic <- data.table(mes = 1:12,
                    pic = c(5,5,5,5,5,4,4,4,5,5,5,5),
                    fin = c(10,10,8,8,8,7,7,7,9,9,9,10))
  m <- as.integer(format(nit, "%m"))
  p$pic_utc <- cic$pic[m]; p$final_utc <- cic$fin[m]
}

# ----------------------------------------------- encara arriba a temps?
# Si l'ordinador ha estat apagat i la tasca s'executa amb retard, el pronostic
# podria sortir quan la nit ja ha comencat o fins i tot acabat. Un post aixi no
# informa de res i queda malament. Des que el post cobreix tambe la nit, la
# finestra pronosticada comenca a les 21 hora local del dia anterior, i aquest
# es el limit: publicar mes tard seria anunciar una nit ja en marxa. Abans el
# limit eren les 22 UTC, que son les 00 locals, i no servia de res.
# Es construeix en hora local i es converteix a UTC perque l'horari d'estiu no
# desplaci el limit mitja any.
# Dos llindars, perque les dues finestres del post no caduquen alhora: la
# nit va de les 21 a les 6 locals i el mati de les 6 a les 11. Abans n'hi
# havia prou que haguessin passat les 21 per no publicar res, i aixo
# llencava posts perfectament utils: el 30/11/2026 i el 7/12/2026 GitHub va
# descartar els crons del mati i les passades que van sobreviure van
# arrencar cap a les 20:20 UTC. A aquella hora nomes havia passat una hora
# de les nou de la nit i el mati sencer encara era per venir.
#
# Passades les 21 locals la nit ja no s'anuncia pero el mati si: es publica
# sense la linia de la nit, i la capcalera passa sola de "nit i mati" a
# "mati" perque depen que linia_nit existeixi. Passades les 2 de la
# matinada no es publica res.
en_utc <- function(dia, hora) {
  t <- as.POSIXct(sprintf("%s %s", format(dia), hora), tz = "Europe/Madrid")
  attr(t, "tzone") <- "UTC"
  t
}
inici_nit  <- en_utc(as.Date(nit) - 1, "21:00:00")
limit_mati <- en_utc(as.Date(nit),     "02:00:00")
ara <- Sys.time(); attr(ara, "tzone") <- "UTC"
if (!NOMES_PROVA && ara > limit_mati) {
  cat(sprintf("Massa tard: son les %s UTC i la nit del %s ja es acabant.\n",
              format(ara, "%Y-%m-%d %H:%M"), format(nit)))
  cat("No es publica res.\n")
  quit(save = "no")
}
NIT_JA_COMENCADA <- !NOMES_PROVA && ara >= inici_nit
if (NIT_JA_COMENCADA)
  cat("La nit ja ha comencat: es publica nomes la part del mati.\n")

# ------------------------------------------------------- ja s'ha publicat?
# Compte: la variable NO es pot dir 'nit', perque dins del data.table el nom
# quedaria capturat per la columna homonima i la condicio seria sempre certa,
# cosa que bloquejaria tots els posts a partir del primer enviat.
nit_txt <- as.character(nit)
if (file.exists(REGISTRE) && !NOMES_PROVA) {
  reg <- fread(REGISTRE)
  if (nrow(reg) && any(as.character(reg$nit) == nit_txt & as.logical(reg$enviat))) {
    cat("Ja s'havia publicat el post de la nit del", nit_txt, "- no es repeteix.\n")
    quit(save = "no")
  }
}

# ------------------------------------------------------------- redaccio
pc <- round(100 * p$p_bot)
hora_local <- function(h_utc, data) {           # sense zero al davant
  as.integer(format(as.POSIXct(sprintf("%s %02d:00:00", format(data), h_utc), tz = "UTC"),
                    tz = "Europe/Madrid", format = "%H"))
}
mesos <- c("gener","febrer","març","abril","maig","juny","juliol","agost",
           "setembre","octubre","novembre","desembre")
m_i   <- as.integer(format(nit, "%m"))
dia_n <- as.integer(format(nit, "%d"))
# Apostrofacio catalana, dues regles independents:
#  1) l'article "del" passa a "de l'" davant de vocal. Els unics dies que es
#     llegeixen comencant per vocal son l'1 (u) i l'11 (onze); tots els altres
#     comencen per consonant: dos, tres, quatre, cinc, sis, set, vuit, nou,
#     deu, dotze... vint, trenta.
#  2) la preposicio "de" passa a "d'" davant dels mesos que comencen per vocal:
#     abril, agost i octubre.
art_dia  <- if (dia_n %in% c(1, 11)) "de l'" else "del "
prep_mes <- if (m_i %in% c(4, 8, 10)) "d'" else "de "
data_txt <- sprintf("%s%d %s%s", art_dia, dia_n, prep_mes, mesos[m_i])

# 1F4A8 ratxa de vent | 1F343 fulla al vent | 1F305 alba: calma, no son
# hi ha valor? (NULL si la columna encara no existeix al registre, NA si falta)
te <- function(x) length(x) == 1L && !is.na(x)

# L'emoji surt de la INTENSITAT esperada, no de la probabilitat: es mes
# intuitiu que un mati de 12 km/h gairebe segurs no porti cara de calma.
emoji <- if (te(p$u_mati_pred) && p$u_mati_pred >= 14) "\U0001F4A8" else
         if (te(p$u_mati_pred) && p$u_mati_pred >=  8) "\U0001F343" else "\U0001F305"
adjectiu <- function(u) {
  if (!te(u)) return("")
  if (u >= 17) " (molt forta)" else if (u >= 14) " (forta)"   else
  if (u >= 11) " (moderada)"   else if (u >=  8) " (suau)"    else
  if (u >=  6) " (molt suau)"  else " (pràcticament calma)"
}
# La intensitat esperada surt SEMPRE. Amb un sol llindar, un mati de 9,6 km/h
# previstos es publicava com a "no fara gaire aire" quan era exactament una
# saligarda lleugera: el model ho sabia i el post ho llencava.
# Dues finestres: la nit (21-6), quan el drenatge s'engega i va creixent, i el
# mati (6-11), quan la gent surt. Amb dos numeros al post, "intensitat
# esperada" ja no deia de que parlava i s'ha hagut d'etiquetar cadascun.
linia_nit <- if (te(p$u_nit_pred) && !NIT_JA_COMENCADA)
  sprintf("Nit (21-6 h): ~%.0f km/h%s", p$u_nit_pred, adjectiu(p$u_nit_pred)) else NULL
linia_int <- if (te(p$u_mati_pred))
  sprintf("Mat\u00ed (6-11 h): ~%.0f km/h%s", p$u_mati_pred, adjectiu(p$u_mati_pred)) else
  "No far\u00e0 gaire aire, segurament"

# L'escala i la linia de dubte es calculen igualment i van a parar al butlleti
# i a derived/pronostics.csv, pero NO al post: al post hi va nomes el resultat
# mes probable. Menys soroll per a qui el llegeix cada dia; la incertesa queda
# registrada per poder verificar la destresa mes endavant.
esc <- list(p$p8, p$p11, p$p14)
linia_esc <- if (all(vapply(esc, te, logical(1))))
  sprintf("Prob.: \u22658 km/h %.0f %% \u00b7 \u226511 %.0f %% \u00b7 \u226514 %.0f %%",
          100*esc[[1]], 100*esc[[2]], 100*esc[[3]]) else
  sprintf("Probabilitat: %d %%", pc)

# Quan la probabilitat central es a prop de la moneda a l'aire, el post es
# llegeix igual que un de segur i no ho es. El cas mes util de senyalar es
# justament aquest: no sabem de quina banda cau.
# El dubte no es sempre el mateix: a vegades no sabem SI es notara, i a
# vegades ja sabem que si pero no QUANT. Cal dir-ho be o el missatge enganya.
dubtos <- function(x) te(x) && x >= 0.35 && x <= 0.65
linia_dubte <- if (dubtos(p$p8))
  "Matí dubtós: tant pot quedar en no-res com notar-se" else
  if (dubtos(p$p11))
  "Es notarà, però no està clar si arribarà a moderada" else
  if (dubtos(p$p14))
  "Podria arribar a forta, però no és segur" else NULL

# A l'estiu el gruix del drenatge es entre les 6 i les 9: la mitjana de tota la
# finestra queda baixa i el post semblaria dir que no fara aire quan a primera
# hora si que en fa. Quan el tram fort destaca clarament, s'avisa.
linia_1a <- if (te(p$u_1a_pred) && te(p$u_mati_pred) &&
                p$u_1a_pred - p$u_mati_pred >= 2.5 && p$u_1a_pred >= 8)
  sprintf("M\u00e9s marcat a primera hora: ~%.0f km/h fins a les 9 h", p$u_1a_pred) else NULL
# "s'atura", no "afluixa": final_utc es l'ULTIMA hora amb component vall
# avall >= 5 km/h (06_index_saligarda.R), o sigui el final de l'episodi i no
# una simple davallada. El drenatge ja ve afluixant des del pic; el que passa
# a aquesta hora es que el sol desfa la inversio i el flux s'acaba del tot.
linia_hora <- if (te(p$p11) && p$p11 >= 0.5)
  sprintf("M\u00e0xim cap a les %d h, va afluixant i s'atura cap a les %d h",
          hora_local(p$pic_utc, nit), hora_local(p$final_utc, nit)) else NULL
# \u00b0 es el simbol de grau; \u00ba es l'ordinal masculi i no toca aqui
linia_wc <- if (te(p$wc_min_pred) && p$wc_min_pred <= 5)
  sprintf("Sensaci\u00f3 m\u00ednima: %.0f \u00b0C", p$wc_min_pred) else NULL

capcalera <- sprintf("%s Saligarda \u00b7 %s %s", emoji,
                     if (!is.null(linia_nit)) "nit i mat\u00ed" else "mat\u00ed", data_txt)
munta <- function(opc) paste(c(capcalera, linia_nit, linia_int, opc,
                               "#laGarriga #Congost"), collapse = "\n")

# X talla a 280 caracters. Abans, passar-se aturava el script i aquell dia no
# es publicava res: una linia de mes es menjava el post sencer. Ara les linies
# opcionals cauen per ordre invers d'importancia fins que hi cap. La primera a
# caure es la de les hores, que es la mes llarga i, a mes, surt de la mediana
# estacional dels episodis i no pas del pronostic del dia.
opcionals <- list(linia_1a, linia_hora, linia_wc)
for (i in c(2L, 3L, 1L)) {
  if (nchar(text <- munta(unlist(opcionals))) <= 280) break
  opcionals[i] <- list(NULL)
}
text <- munta(unlist(opcionals))

cat("\n---------------- post ----------------\n"); cat(text, "\n")
cat(sprintf("--------------------------------------\n%d car\u00e0cters\n\n", nchar(text)))
if (nchar(text) > 280)
  stop("el post passa de 280 caracters ni traient-ne cap linia opcional")
writeLines(text, "post_x.txt")

# ------------------------------------------------------------- enviament
# Les credencials poden venir de dos llocs: un fitxer local (a l'ordinador de
# casa) o variables d'entorn (a GitHub Actions, que les injecta des dels
# secrets del repositori). Primer es miren les variables d'entorn.
llegeix_credencials <- function() {
  e <- list(api_key = Sys.getenv("X_API_KEY"),
            api_secret = Sys.getenv("X_API_SECRET"),
            access_token = Sys.getenv("X_ACCESS_TOKEN"),
            access_token_secret = Sys.getenv("X_ACCESS_TOKEN_SECRET"))
  if (all(nzchar(unlist(e)))) return(list(cr = e, font = "variables d'entorn"))
  if (file.exists(FITXER_CREDENCIALS))
    return(list(cr = fromJSON(FITXER_CREDENCIALS), font = FITXER_CREDENCIALS))
  NULL
}

# --------------------------------------------------------------- verificacio
# Comprova les credencials contra un endpoint de NOMES LECTURA i surt. Serveix
# per separar "les claus son dolentes" de "hi ha un problema en publicar", que
# des de fora es veuen igual (401 als dos casos).
if ("--verifica" %in% commandArgs(trailingOnly = TRUE)) {
  cr <- llegeix_credencials()
  if (is.null(cr)) { cat("No hi ha credencials enlloc.\n"); quit(save = "no", status = 1) }
  k <- cr$cr
  cat("Credencials de:", cr$font, "\n")
  # Llargades esperades a X. Si alguna no quadra, ja sabem quin secret revisar
  # sense haver de veure'n mai el valor.
  esperat <- c(api_key = 25L, api_secret = 50L,
               access_token = 50L, access_token_secret = 45L)
  for (nm in names(esperat)) {
    v <- k[[nm]]; n <- nchar(v)
    ok <- if (nm == "access_token") n >= 45 && n <= 60 else n == esperat[[nm]]
    cat(sprintf("  %-20s %3d caracters (esperat %d) %s\n", nm, n, esperat[[nm]],
                if (ok) "OK" else "<-- NO QUADRA"))
  }
  if (!grepl("-", k$access_token, fixed = TRUE))
    cat("  l'Access Token no porta guio: no sembla d'OAuth 1.0a\n")
  # Els espais al final son l'error mes frequent en enganxar secrets
  bruts <- names(k)[vapply(k, function(x) x != trimws(x), logical(1))]
  if (length(bruts))
    cat("  ATENCIO, amb espais o salts de linia al davant o darrere:",
        paste(bruts, collapse = ", "), "\n")
  U <- "https://api.x.com/2/users/me"
  ap <- oauth_app("saligarda", key = k$api_key, secret = k$api_secret)
  sg <- oauth_signature(U, "GET", ap, k$access_token, k$access_token_secret)
  ec <- function(x) URLencode(as.character(x), reserved = TRUE)
  au <- paste0("OAuth ", paste0(names(sg), '="', vapply(sg, ec, character(1)), '"',
                                collapse = ", "))
  rr <- GET(U, add_headers(Authorization = au))
  cat(sprintf("\n  GET /2/users/me -> HTTP %d\n", status_code(rr)))
  if (status_code(rr) == 200) {
    u <- content(rr)$data
    cat(sprintf("  CREDENCIALS CORRECTES: autenticat com a @%s (%s)\n", u$username, u$name))
    cat("  Si la publicacio falla amb 403, es el permis d'escriptura dels tokens.\n")
  } else {
    cat("  ", substr(content(rr, "text", encoding = "UTF-8"), 1, 300), "\n", sep = "")
    cat("\n  Un 401 aqui vol dir que les quatre claus no son valides com a joc.\n")
    cat("  Causa mes frequent: haver posat el Client ID i el Client Secret\n")
    cat("  (OAuth 2.0) en comptes de l'API Key i l'API Key Secret (OAuth 1.0a).\n")
  }
  quit(save = "no", status = if (status_code(rr) == 200) 0 else 1)
}

enviat <- FALSE; detall <- ""
credencials <- if (NOMES_PROVA) NULL else llegeix_credencials()
if (NOMES_PROVA) {
  detall <- "mode prova: no s'ha enviat"
} else if (is.null(credencials)) {
  # no s'hi posa la ruta completa: aquest registre es public al repositori
  detall <- "sense credencials (ni variables d'entorn ni fitxer local)"
} else {
  cr <- credencials$cr
  cat("Credencials llegides de:", credencials$font, "\n")
  URL <- "https://api.x.com/2/tweets"
  app <- oauth_app("saligarda", key = cr$api_key, secret = cr$api_secret)
  sig <- oauth_signature(URL, "POST", app, cr$access_token, cr$access_token_secret)
  # oauth_signature() retorna una LLISTA de parametres, no una configuracio de
  # peticio: passar-la a POST(config=) no genera cap capcalera i la peticio surt
  # sense autenticar (error 401). Cal muntar la capcalera Authorization a ma.
  # Amb OAuth 1.0a i cos JSON, el cos NO entra a la signatura.
  enc <- function(x) URLencode(as.character(x), reserved = TRUE)
  auth <- paste0("OAuth ", paste0(names(sig), '="', vapply(sig, enc, character(1)), '"',
                                  collapse = ", "))
  r <- try(POST(URL, add_headers(Authorization = auth),
                body = list(text = text), encode = "json"), silent = TRUE)
  if (inherits(r, "try-error")) {
    detall <- paste("error de xarxa:", conditionMessage(attr(r, "condition")))
  } else if (status_code(r) %in% c(200L, 201L)) {
    enviat <- TRUE
    detall <- paste("id", content(r)$data$id)
  } else if (status_code(r) == 403L &&
             grepl("duplicate", content(r, "text", encoding = "UTF-8"),
                   ignore.case = TRUE)) {
    # X pot CREAR el post i tot seguit respondre 403 "duplicate content". Va
    # passar el 26/10/2026: el registre deia que no s'havia enviat i el post
    # era al perfil. Tractar-ho com a fracas te dues consequencies dolentes:
    # el registre menteix, i el guarda de duplicats (que mira la columna
    # 'enviat') no s'activa, de manera que la passada seguent ho torna a
    # intentar. Un 403 de duplicat vol dir, per definicio, que el contingut
    # ja hi es: per tant, publicat.
    enviat <- TRUE
    detall <- "403 duplicat: X diu que el post ja hi era (resposta sense id)"
  } else {
    detall <- sprintf("HTTP %d: %s", status_code(r),
                      substr(content(r, "text", encoding = "UTF-8"), 1, 200))
  }
}
cat(if (enviat) "PUBLICAT: " else "NO publicat: ", detall, "\n", sep = "")

# Codi de sortida. Fins ara 'codi_sortida' es consultava al final pero no
# s'assignava enlloc: exists() donava FALSE i el script sortia sempre amb 0,
# de manera que una publicacio fallida apareixia com a 'success' a GitHub
# Actions i no se'n sabia res. Nomes es fracas si hi havia credencials i tot
# i aixi no s'ha publicat; no tenir-ne (execucio local) o anar en mode prova
# no ho son.
codi_sortida <- if (!NOMES_PROVA && !is.null(credencials) && !enviat) 1L else 0L

fwrite(data.table(moment = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                  nit = as.character(nit), probabilitat = pc,
                  # 'u_pred', no 'u_mati_pred': fwrite amb append no reescriu
                  # la capcalera, i fins al 2026-09-10 aqui hi anava l'index
                  # de la nit sencera (00-10 UTC). Del 2026-09-10 enca, es el
                  # de 6-11 hora local. Son magnituds diferents: qui verifiqui
                  # el registre ha de tallar per aquesta data.
                  u_pred = p$u_mati_pred, enviat = enviat, detall = detall,
                  text = gsub("\n", " | ", text)),
       REGISTRE, append = file.exists(REGISTRE))

if (exists("codi_sortida") && codi_sortida != 0L)
  quit(save = "no", status = codi_sortida)
