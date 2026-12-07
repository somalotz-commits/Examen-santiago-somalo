# =============================================================================
# Examen E3 - Parte B: herramienta de riesgo (Programación en Finanzas, FIN443, UAI 2026)
# Autor: Santiago Somalo
#
# Uso (un solo comando, sin tocar el código):
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
#   Ej.: Rscript herramienta_E3.R ../base_E3 21608538-8 salida
#
# Une las piezas de los desafíos sobre datos crudos que no ha visto:
#   D4  lector de datos crudos -> retornos -> VaR/ES, backtest, Kupiec, Christoffersen, beta
#   D5  curva NSS, put Black-Scholes (Merton), collar, bonos (duración, convexidad, shock)
#   D6  habilidad o suerte (t clásico y Newey-West), GARCH por grilla, QLIKE fuera de muestra
#
# Escribe en <carpeta_salida>:
#   resultados_E3.csv   (metrica,valor): las 30 métricas de metricas_E3.csv, en ese orden
#   riesgo_D4.csv, resultados_D5.csv, resultados_D6.csv   salidas completas de cada pieza
#   calidad_datos_E3.csv   bitácora: qué problema trae cada archivo y cuántas filas/días afecta
#   backtest_D4.csv, serie_cartera.csv
#   datos_limpios/      copias corregidas de las bases (la carpeta de datos NO se modifica)
#
# Solo R base (si data.table está instalado lo usa para leer más rápido; da lo mismo).
# No usa setwd() ni rutas fijas. Tarda alrededor de 1 minuto.
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1, scipen = 0)
t_ini  <- Sys.time()
avisar <- function(...) message(sprintf("[%5.1f min] ", as.numeric(difftime(Sys.time(), t_ini, units = "mins"))), ...)

# ----------------------------------------------------------------------------
# 0. ARGUMENTOS
# ----------------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3 && interactive()) {
  # Ejecutado con "Source" en RStudio (sin argumentos): usa la carpeta actual.
  # Desde la terminal (como lo corre el profesor) siempre se usan los 3 argumentos.
  args <- c("base_E3", "216085388", "salida")
  message("Sin argumentos: uso datos = base_E3, RUT = 216085388, salida = salida (carpeta actual: ", getwd(), ")")
}
if (length(args) < 3) {
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
}
DATOS  <- normalizePath(args[1], mustWork = TRUE)
RUT    <- args[2]
SALIDA <- args[3]
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
SALIDA <- normalizePath(SALIDA, mustWork = TRUE)
dir.create(file.path(SALIDA, "datos_limpios"), showWarnings = FALSE)
ruta  <- function(f) {                         # busca el archivo sin importar mayúsculas
  p <- file.path(DATOS, f)
  if (file.exists(p)) return(p)
  l <- list.files(DATOS); k <- which(tolower(l) == tolower(f))
  if (length(k)) return(file.path(DATOS, l[k[1]]))
  stop("No encuentro ", f, " en ", DATOS, call. = FALSE)
}
sal_f <- function(f) file.path(SALIDA, f)
lim_f <- function(f) file.path(SALIDA, "datos_limpios", f)
usa_dt <- requireNamespace("data.table", quietly = TRUE) && Sys.getenv("E3_SIN_DT") == ""
fm  <- function(x) ifelse(is.na(x) | !is.finite(x), "NA", sprintf("%.15g", x))
bitacora <- list()
anotar <- function(archivo, problema, cantidad, tratamiento)
  bitacora[[length(bitacora) + 1]] <<- data.frame(archivo = archivo, problema = problema,
                                                   cantidad = cantidad, tratamiento = tratamiento)
escribir <- function(df, archivo) write.csv(df, archivo, row.names = FALSE, quote = FALSE)

# ----------------------------------------------------------------------------
# 1. FUNCIONES DE LECTURA (las del D4-D6)
# ----------------------------------------------------------------------------
mirar_cabecera <- function(archivo) {
  l   <- readLines(archivo, n = 1, warn = FALSE)
  l   <- sub("^\xef\xbb\xbf", "", l, useBytes = TRUE)
  sep <- if (grepl(";", l, fixed = TRUE)) ";" else if (grepl("\t", l, fixed = TRUE)) "\t" else ","
  list(sep = sep, dec = if (sep == ";") "," else ".", cab = tolower(trimws(strsplit(l, sep, fixed = TRUE)[[1]])))
}
# lee solo las columnas 'pos' (orden creciente) con las clases 'tipos'
leer_csv <- function(archivo, pos, tipos, header = TRUE) {
  s <- mirar_cabecera(archivo)
  if (usa_dt) {
    x <- data.table::fread(archivo, sep = s$sep, dec = s$dec, header = header, select = pos,
                           colClasses = "character", data.table = FALSE, showProgress = FALSE)
  } else {
    cc <- rep("NULL", length(s$cab)); cc[pos] <- "character"
    x  <- read.table(archivo, sep = s$sep, header = header, colClasses = cc, quote = "\"",
                     comment.char = "", na.strings = c("NA", ""), strip.white = TRUE, fill = TRUE,
                     check.names = FALSE)
  }
  for (k in seq_along(tipos))
    x[[k]] <- if (tipos[k] == "character") trimws(as.character(x[[k]])) else a_numero(x[[k]])
  x
}
# archivo chico completo como texto (salta líneas "#" y vacías)
leer_texto <- function(archivo) {
  l <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  l <- sub("^\xef\xbb\xbf", "", l, useBytes = TRUE)
  l <- l[nzchar(trimws(l)) & !grepl("^[[:space:]]*#", l)]
  sep <- if (grepl(";", l[1], fixed = TRUE)) ";" else if (grepl("\t", l[1], fixed = TRUE)) "\t" else ","
  x <- read.table(text = l, sep = sep, header = TRUE, colClasses = "character", quote = "\"",
                  comment.char = "", na.strings = character(0), strip.white = TRUE, fill = TRUE,
                  check.names = FALSE)
  names(x) <- tolower(trimws(sub("^\xef\xbb\xbf", "", names(x), useBytes = TRUE)))
  for (j in names(x)) x[[j]] <- trimws(x[[j]])
  attr(x, "comentarios") <- sum(grepl("^[[:space:]]*#", readLines(archivo, warn = FALSE)))
  x
}
# texto -> número: coma decimal, signo %, espacios
a_numero <- function(x) {
  x <- gsub("[[:space:]%]", "", as.character(x))
  x <- ifelse(grepl(",", x, fixed = TRUE) & !grepl(".", x, fixed = TRUE), sub(",", ".", x, fixed = TRUE), x)
  x <- gsub(",", "", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
normalizar <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9 ._%-]", "", x, useBytes = TRUE)
  trimws(gsub("[[:space:]_-]+", " ", x))
}
posiciones <- function(cab, nombres, defecto) {
  mapply(function(nm, d) { i <- which(cab %in% nm); if (length(i)) i[1] else d },
         nombres, defecto, SIMPLIFY = TRUE, USE.NAMES = FALSE)
}
# fechas: aaaa-mm-dd, aaaa/mm/dd, dd/mm/aaaa, dd-mm-aaaa, aaaammdd -> entero (días desde 1970-01-01)
a_fecha <- function(x) {
  x <- trimws(as.character(x))
  u <- unique(x); u <- u[!is.na(u) & nzchar(u)]
  d <- rep(NA_integer_, length(u))
  iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", u)
  isl <- grepl("^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}", u)
  sl  <- grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}", u)
  gu  <- grepl("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}", u)
  cmp <- grepl("^[0-9]{8}$", u)
  if (any(iso)) d[iso] <- as.integer(as.Date(substr(u[iso], 1, 10), format = "%Y-%m-%d"))
  if (any(isl)) d[isl] <- as.integer(as.Date(substr(u[isl], 1, 10), format = "%Y/%m/%d"))
  if (any(sl))  d[sl]  <- as.integer(as.Date(substr(u[sl], 1, 10),  format = "%d/%m/%Y"))
  if (any(gu))  d[gu]  <- as.integer(as.Date(substr(u[gu], 1, 10),  format = "%d-%m-%Y"))
  if (any(cmp)) d[cmp] <- as.integer(as.Date(u[cmp], format = "%Y%m%d"))
  d[match(x, u)]
}
txt_fecha <- function(d) format(as.Date(d, origin = "1970-01-01"))
# regla 3 del D4: fila del maestro cuyo ticker estaba vigente (desde <= fecha <= hasta)
asignar_fila <- function(tk, fe, mo) {
  f   <- match(tk, mo$ticker)
  out <- rep(NA_integer_, length(tk))
  for (j in seq_len(max(table(mo$ticker))) - 1L) {
    cand <- f + j
    k    <- which(is.na(out) & !is.na(f) & cand <= nrow(mo))
    if (length(k)) {
      c2 <- cand[k]
      ok <- mo$ticker[c2] == tk[k] & fe[k] >= mo$desde[c2] & fe[k] <= mo$hasta[c2]
      out[k[ok]] <- c2[ok]
    }
  }
  out
}
# parámetros en formato ancho (o largo nombre,valor)
leer_param <- function(f) {
  p <- leer_texto(ruta(f))
  conocidos <- c("alfa", "inicio", "fecha_valoracion", "ventana")
  if (ncol(p) == 2 && !any(names(p) %in% conocidos))              # formato largo: nombre,valor
    p <- setNames(as.data.frame(t(p[[2]])), normalizar(p[[1]]))
  names(p) <- gsub(" ", "_", normalizar(names(p)))
  p
}
sumar_meses <- function(fecha, m) {
  f  <- as.POSIXlt(as.Date(fecha, origin = "1970-01-01"))
  y  <- f$year + 1900; mo <- f$mon + m; d <- f$mday
  y  <- y + mo %/% 12; mo <- mo %% 12
  primero <- as.Date(sprintf("%04d-%02d-01", y, mo + 1))
  sig_mes <- as.Date(sprintf("%04d-%02d-01", y + (mo + 1) %/% 12, (mo + 1) %% 12 + 1))
  ult_dia <- as.integer(format(sig_mes - 1, "%d"))
  as.integer(primero + pmin(d, ult_dia) - 1)
}
xlogy  <- function(x, y) ifelse(x == 0, 0, x * log(y))
kupiec <- function(x, N, p) {
  ph <- x / N
  lr <- -2 * (xlogy(N - x, 1 - p) + xlogy(x, p)) + 2 * (xlogy(N - x, 1 - ph) + xlogy(x, ph))
  c(LR = lr, p = pchisq(lr, 1, lower.tail = FALSE))
}
christoffersen <- function(I, x, N, p) {
  a0 <- I[-length(I)]; b0 <- I[-1]
  n00 <- sum(a0 == 0 & b0 == 0); n01 <- sum(a0 == 0 & b0 == 1)
  n10 <- sum(a0 == 1 & b0 == 0); n11 <- sum(a0 == 1 & b0 == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pi_ <- (n01 + n11) / (n00 + n01 + n10 + n11)
  lr_ind <- -2 * (xlogy(n00 + n10, 1 - pi_) + xlogy(n01 + n11, pi_)) +
             2 * (xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11))
  lr_cc <- unname(kupiec(x, N, p)["LR"]) + lr_ind
  c(LR_ind = lr_ind, p_ind = pchisq(lr_ind, 1, lower.tail = FALSE),
    LR_cc = lr_cc, p_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
}

# ----------------------------------------------------------------------------
# 2. PARÁMETROS Y CARTERA DEL RUT
# ----------------------------------------------------------------------------
p4 <- leer_param("parametros_riesgo.csv")
p5 <- leer_param("parametros_D5.csv")
p6 <- leer_param("parametros_D6.csv")
pn <- function(p, nm) a_numero(p[[nm]][1])
pct_a_frac <- function(x) if (is.finite(x) && x > 1) x / 100 else x            # 99 -> 0.99
# D4
ALFA4 <- pct_a_frac(pn(p4, "alfa")); V4 <- as.integer(round(pn(p4, "ventana"))); LAMBDA4 <- pn(p4, "lambda")
GA4   <- pn(p4, "garch_alfa"); GB4 <- pn(p4, "garch_beta"); INICIO4 <- a_fecha(p4$inicio[1])
# D5
FECHA_VAL <- a_fecha(p5$fecha_valoracion[1]); INICIO5 <- a_fecha(p5$inicio[1])
V5 <- as.integer(round(pn(p5, "ventana"))); LAMBDA5 <- pn(p5, "lambda")
GA5 <- pn(p5, "garch_alfa"); GB5 <- pn(p5, "garch_beta")
S0 <- pn(p5, "s0"); K_PUT <- pn(p5, "k_put"); if (K_PUT > 2) K_PUT <- K_PUT / 100
TM <- pn(p5, "t"); H5 <- as.integer(round(pn(p5, "horizonte_dias")))
NB <- as.integer(round(pn(p5, "n_binomial"))); N_MC <- as.integer(round(pn(p5, "n_mc")))
SEMILLA <- as.integer(round(pn(p5, "semilla_mc"))); SHOCK_PB <- pn(p5, "shock_pb")
K <- K_PUT * S0
# D6
INICIO6 <- a_fecha(p6$inicio[1]); FIN_EST <- a_fecha(p6$fin_estimacion[1])
ALFA6 <- pct_a_frac(pn(p6, "alfa")); V6 <- as.integer(round(pn(p6, "ventana"))); LAMBDA6 <- pn(p6, "lambda")
GA6 <- pn(p6, "garch_alfa_d4"); GB6 <- pn(p6, "garch_beta_d4")

# cartera del RUT (se compara el RUT sin puntos, guion ni espacios, K en mayúscula)
limpia_rut <- function(x) toupper(gsub("[^0-9kK]", "", x))
ce <- leer_texto(ruta("carteras_E3.csv"))
cart <- ce[limpia_rut(ce$rut) == limpia_rut(RUT), c("id", "peso")]
if (!nrow(cart)) stop("El RUT ", RUT, " no está en carteras_E3.csv", call. = FALSE)
cart$peso <- a_numero(cart$peso)
cart <- aggregate(peso ~ id, data = cart, FUN = sum)          # por si un id viniera repetido
avisar("cartera de ", RUT, ": ", nrow(cart), " emisores, pesos suman ", round(sum(cart$peso), 6))
escribir(cart, sal_f("cartera.csv"))

# ----------------------------------------------------------------------------
# 3. LECTOR DEL D4: maestro, salidas, precios, tipo de cambio, eventos
# ----------------------------------------------------------------------------
maestro <- leer_csv(ruta("maestro_emisores.csv"), 1:6, rep("character", 6))
names(maestro) <- c("id", "ticker", "bolsa", "moneda", "desde", "hasta")
maestro$bolsa <- toupper(maestro$bolsa); maestro$ticker <- toupper(maestro$ticker)
maestro$desde <- a_fecha(maestro$desde); maestro$hasta <- a_fecha(maestro$hasta)
ids <- sort(unique(maestro$id)); nI <- length(ids)
maestro$idn <- match(maestro$id, ids)
maestro <- maestro[order(maestro$ticker, maestro$desde), ]
mo_scl <- maestro[maestro$bolsa == "SCL", ]; mo_nyc <- maestro[maestro$bolsa == "NYC", ]
anotar("maestro_emisores.csv", "Emisores que cambiaron de ticker (dos filas por id)", sum(table(maestro$id) > 1),
       "Cada fila de precios/evento se asigna al id cuyo ticker estaba vigente en esa fecha")

s_sal <- mirar_cabecera(ruta("salidas_de_bolsa.csv"))
pp  <- posiciones(s_sal$cab, list("id", "ultimo_dia", "retorno_final"), c(1, 2, 3)); oo <- order(pp)
sal <- leer_csv(ruta("salidas_de_bolsa.csv"), pp[oo], c("character", "character", "numeric")[oo])
names(sal) <- c("id", "ultimo_dia", "retorno_final")[oo]
if (s_sal$sep == ";")
  anotar("salidas_de_bolsa.csv", "Viene en formato chileno (';' y coma decimal) y con una columna extra (evento)",
         nrow(sal), "Se detecta el separador y se leen las columnas por nombre")
ult <- rep(NA_real_, nI); rfin <- rep(NA_real_, nI)
ii  <- match(sal$id, ids)
ult[ii[!is.na(ii)]]  <- a_fecha(sal$ultimo_dia)[!is.na(ii)]
rfin[ii[!is.na(ii)]] <- sal$retorno_final[!is.na(ii)]
escribir(data.frame(id = sal$id, ultimo_dia = txt_fecha(a_fecha(sal$ultimo_dia)), retorno_final = fm(sal$retorno_final)),
         lim_f("salidas_de_bolsa.csv"))

procesar_precios <- function(archivo, mo, es_scl) {
  s  <- mirar_cabecera(archivo)
  nm <- if (es_scl) list(c("fecha", "date"), "ticker", c("cierre", "close"), "version")
        else list(c("date", "fecha"), "ticker", c("close", "cierre"), "version")
  pp <- posiciones(s$cab, nm, c(1, 2, 3, 5)); oo <- order(pp)
  x  <- leer_csv(archivo, pp[oo], c("character", "character", "numeric", "numeric")[oo])
  names(x) <- c("fecha", "ticker", "cierre", "version")[oo]
  n_filas <- nrow(x)
  fe <- a_fecha(x$fecha); tk <- toupper(x$ticker); cl <- x$cierre; ver <- x$version
  rm(x)
  dias <- sort(unique(fe[!is.na(fe)]))
  malas <- is.na(fe) | is.na(tk) | !is.finite(cl) | cl <= 0
  fe <- fe[!malas]; tk <- tk[!malas]; cl <- cl[!malas]; ver <- ver[!malas]
  # regla 2: por par (fecha, ticker) vale la version más alta
  utk <- unique(tk); key <- (as.numeric(match(tk, utk)) - 1) * 100000 + match(fe, dias)
  ver[is.na(ver)] <- -Inf
  o    <- order(key, ver, method = "radix")
  keep <- o[!duplicated(key[o], fromLast = TRUE)]
  n_dup <- length(key) - length(keep)
  fe <- fe[keep]; tk <- tk[keep]; cl <- cl[keep]
  # regla 3: ticker -> id
  fila <- asignar_fila(tk, fe, mo)
  g <- !is.na(fila); n_sin_id <- sum(!g)
  idn <- mo$idn[fila[g]]; fe <- fe[g]; cl <- cl[g]
  # regla 4: filas posteriores a ultimo_dia no cuentan
  u <- ult[idn]; post <- !is.na(u) & fe > u
  list(n_filas = n_filas, dias = dias, n_malas = sum(malas), n_dup = n_dup, n_sin_id = n_sin_id,
       n_post = sum(post), id = idn[!post], fecha = fe[!post], cierre = cl[!post],
       scl = rep(es_scl, sum(!post)))
}
avisar("leyendo precios de Santiago...")
scl <- procesar_precios(ruta("precios_SCL.csv"), mo_scl, TRUE)
avisar("leyendo precios de Nueva York...")
nyc <- procesar_precios(ruta("precios_NYC.csv"), mo_nyc, FALSE)
for (b in list(list("precios_SCL.csv", scl), list("precios_NYC.csv", nyc))) {
  x <- b[[2]]
  anotar(b[[1]], "Filas desordenadas (ni por fecha ni por ticker)", x$n_filas, "Se ordenan por emisor y fecha")
  anotar(b[[1]], "Filas corregidas: par fecha-ticker repetido", x$n_dup, "Vale la fila con la version más alta")
  anotar(b[[1]], "Filas posteriores al ultimo_dia de su emisor (salió de bolsa)", x$n_post, "No cuentan")
  if (x$n_malas) anotar(b[[1]], "Filas con fecha, ticker o precio ilegible/no positivo", x$n_malas, "Se descartan")
  if (x$n_sin_id) anotar(b[[1]], "Filas cuyo ticker no estaba vigente en esa fecha", x$n_sin_id, "Se descartan")
}
dias <- sort(unique(c(scl$dias, nyc$dias))); nD <- length(dias)         # regla 1
P <- data.frame(id = c(scl$id, nyc$id), fecha = c(scl$fecha, nyc$fecha),
                cierre = c(scl$cierre, nyc$cierre), scl = c(scl$scl, nyc$scl))
P$dx <- match(P$fecha, dias)
rm(scl, nyc); invisible(gc(FALSE))

# regla 5: tipo de cambio (último valor disponible anterior)
s_tc <- mirar_cabecera(ruta("tipo_cambio.csv"))
hay_cab <- !grepl("^[0-9]{1,4}[-/][0-9]{1,2}[-/][0-9]{1,4}", s_tc$cab[1])
tc <- leer_csv(ruta("tipo_cambio.csv"), 1:2, c("character", "numeric"), header = hay_cab)
names(tc) <- c("fecha", "tc")
tc$fecha <- a_fecha(tc$fecha)
tc <- tc[!is.na(tc$fecha) & is.finite(tc$tc) & tc$tc > 0, ]
tc <- tc[order(tc$fecha), ]; tc <- tc[!duplicated(tc$fecha, fromLast = TRUE), ]
Xd <- tc$tc[pmax(findInterval(dias, tc$fecha), 1L)]
anotar("tipo_cambio.csv", "Días hábiles del fondo sin tipo de cambio", sum(!(dias %in% tc$fecha)),
       "Se usa el último valor disponible anterior")
escribir(data.frame(fecha = txt_fecha(dias), clp_por_usd = fm(Xd), relleno = as.integer(!(dias %in% tc$fecha))),
         lim_f("tipo_cambio_dias_fondo.csv"))

# eventos: ticker vigente en la fecha -> id
ev <- leer_csv(ruta("eventos_corporativos.csv"), 1:4, c("character", "character", "character", "numeric"))
names(ev) <- c("ticker", "fecha", "tipo", "valor")
ev$ticker <- toupper(ev$ticker); ev$fecha <- a_fecha(ev$fecha); ev$tipo <- toupper(trimws(ev$tipo))
ev$idn <- maestro$idn[asignar_fila(ev$ticker, ev$fecha, maestro)]
cart_idn <- match(cart$id, ids)
if (anyNA(cart_idn)) stop("Hay ids de la cartera que no están en el maestro: ", paste(cart$id[is.na(cart_idn)], collapse = ", "))
anotar("eventos_corporativos.csv", "Splits (los precios no vienen ajustados)", sum(ev$tipo == "SPLIT"),
       "k_t multiplica el precio del día del split")
anotar("eventos_corporativos.csv", "Dividendos (no están en los precios)", sum(ev$tipo == "DIVIDENDO"),
       "D_t se suma al precio el día ex (en moneda de su bolsa, convertido a USD)")
anotar("eventos_corporativos.csv", "Eventos de emisores de su cartera (splits / dividendos)",
       sprintf("%d / %d", sum(ev$tipo == "SPLIT" & ev$idn %in% cart_idn), sum(ev$tipo == "DIVIDENDO" & ev$idn %in% cart_idn)), "")
ev <- ev[!is.na(ev$idn), ]
ev$dx <- match(ev$fecha, dias); ev <- ev[!is.na(ev$dx), ]
ev$key <- (as.numeric(ev$idn) - 1) * (nD + 1) + ev$dx
sp <- ev[ev$tipo == "SPLIT" & is.finite(ev$valor) & ev$valor > 0, ]
dv <- ev[ev$tipo == "DIVIDENDO" & is.finite(ev$valor), ]
sp_f <- if (nrow(sp)) exp(rowsum(log(sp$valor), sp$key)) else matrix(numeric(0), 0, 1)
dv_f <- if (nrow(dv)) rowsum(dv$valor, dv$key) else matrix(numeric(0), 0, 1)

# regla 6: retorno total en USD, separado en parte de precio y parte de dividendo
#   r_total = (P_t k_t + D_t)/X_t / (P_t'/X_t') - 1 = r_precio + d
o <- order(P$id, P$dx, method = "radix"); P <- P[o, ]; rm(o)
N   <- nrow(P)
key <- (as.numeric(P$id) - 1) * (nD + 1) + P$dx
k   <- rep(1, N); D <- rep(0, N)
m <- match(key, as.numeric(rownames(sp_f))); h <- !is.na(m); k[h] <- sp_f[m[h], 1]
m <- match(key, as.numeric(rownames(dv_f))); h <- !is.na(m); D[h] <- dv_f[m[h], 1]
X   <- Xd[P$dx]; X[!P$scl] <- 1
usd <- P$cierre / X
rpre <- rep(NA_real_, N); rdiv <- rep(NA_real_, N)
j <- which(P$id[-1L] == P$id[-N]) + 1L
rpre[j] <- (P$cierre[j] * k[j] / X[j]) / usd[j - 1L] - 1
rdiv[j] <- (D[j] / X[j]) / usd[j - 1L]
ret <- rpre + rdiv
# precios limpios (sin duplicados, con id vigente, sin filas post-salida, en USD y con k y D del día)
escribir(data.frame(id = ids[P$id], fecha = txt_fecha(P$fecha), bolsa = ifelse(P$scl, "SCL", "NYC"),
                    cierre = fm(P$cierre), tc = fm(X), cierre_usd = fm(usd), split = fm(k),
                    dividendo = fm(D), retorno_total_usd = fm(ret)), lim_f("precios_limpios.csv"))
rm(key, k, D, X, usd, j); invisible(gc(FALSE))
avisar("retornos de ", N, " filas calculados")

# regla 4: retorno_final el primer día hábil del fondo después de ultimo_dia
sale <- which(!is.na(ult) & is.finite(rfin))
d1   <- findInterval(ult[sale], dias) + 1L
sale <- sale[d1 <= nD]; d1 <- d1[d1 <= nD]

# regla 8: índice de mercado equiponderado con todos los emisores
va <- is.finite(ret)
suma <- numeric(nD); cuenta <- tabulate(P$dx[va], nD)
rs <- rowsum(ret[va], P$dx[va]); suma[as.integer(rownames(rs))] <- rs[, 1]
if (length(sale)) {
  rs <- rowsum(rfin[sale], d1); suma[as.integer(rownames(rs))] <- suma[as.integer(rownames(rs))] + rs[, 1]
  cuenta <- cuenta + tabulate(d1, nD)
}
rm_d <- ifelse(cuenta > 0, suma / pmax(cuenta, 1), 0)

# regla 7: cartera con pesos fijos; retorno total, de precio y parte dividendo
w   <- cart$peso
enC <- P$id %in% cart_idn
wC  <- w[match(P$id[enC], cart_idn)]
agrega <- function(x) {
  x[!is.finite(x)] <- 0; out <- numeric(nD)
  rs <- rowsum(wC * x, P$dx[enC]); out[as.integer(rownames(rs))] <- rs[, 1]; out
}
rpre_d <- agrega(rpre[enC]); div_d <- agrega(rdiv[enC])
sC <- sale[sale %in% cart_idn]
if (length(sC)) {
  dd <- d1[match(sC, sale)]
  rs <- rowsum(rfin[sC] * w[match(sC, cart_idn)], dd)
  rpre_d[as.integer(rownames(rs))] <- rpre_d[as.integer(rownames(rs))] + rs[, 1]
  anotar("salidas_de_bolsa.csv", "Emisores de su cartera que salen de bolsa (reciben retorno_final)", length(sC),
         paste(ids[sC], collapse = " "))
}
rtot_d <- rpre_d + div_d                       # retorno total diario de la cartera en USD
rm(P, ret, rpre, rdiv); invisible(gc(FALSE))
escribir(data.frame(fecha = txt_fecha(dias), r_cartera = fm(rtot_d), r_cartera_precio = fm(rpre_d),
                    d_dividendos = fm(div_d), r_mercado = fm(rm_d)), sal_f("serie_cartera.csv"))

# ============================================================================
# 4. PIEZA D4: riesgo y backtest (parametros_riesgo.csv)
# ============================================================================
sel4 <- dias >= INICIO4
f4 <- dias[sel4]; r4 <- rtot_d[sel4]; rm4 <- rm_d[sel4]
n4 <- length(r4); L <- -r4; z4 <- qnorm(ALFA4); p0 <- 1 - ALFA4
VAR_HIST   <- quantile(L, ALFA4, names = FALSE)
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(r4) + sd(r4) * z4
ES_NORMAL  <- -mean(r4) + sd(r4) * dnorm(z4) / (1 - ALFA4)
bt <- if (n4 > V4) (V4 + 1):n4 else integer(0)
vh <- eh <- vn <- rep(NA_real_, n4)
for (t in bt) {
  w_ <- L[(t - V4):(t - 1)]; q_ <- quantile(w_, ALFA4, names = FALSE)
  vh[t] <- q_; eh[t] <- mean(w_[w_ >= q_]); vn[t] <- mean(w_) + sd(w_) * z4
}
s2r <- s2g <- rep(NA_real_, n4 + 1)
s2r[V4 + 1] <- s2g[V4 + 1] <- var(r4[1:V4])
om4 <- (1 - GA4 - GB4) * s2r[V4 + 1]
for (t in (V4 + 2):(n4 + 1)) {
  s2r[t] <- LAMBDA4 * s2r[t - 1] + (1 - LAMBDA4) * r4[t - 1]^2
  s2g[t] <- om4 + GA4 * r4[t - 1]^2 + GB4 * s2g[t - 1]
}
vr <- z4 * sqrt(s2r[1:n4]); vg <- z4 * sqrt(s2g[1:n4])
e_ <- L / sqrt(s2r[1:n4]); vf <- rep(NA_real_, n4)
bt_f <- if (n4 >= 2 * V4 + 1) (2 * V4 + 1):n4 else integer(0)
for (t in bt_f) vf[t] <- sqrt(s2r[t]) * quantile(e_[(t - V4):(t - 1)], ALFA4, names = FALSE)
ih <- as.integer(L > vh); inn <- as.integer(L > vn); ir <- as.integer(L > vr); ig <- as.integer(L > vg); iff <- as.integer(L > vf)
x_h <- sum(ih[bt]); x_n <- sum(inn[bt]); x_r <- sum(ir[bt]); x_g <- sum(ig[bt]); x_f <- sum(iff[bt_f])
NB4 <- length(bt); NBF <- length(bt_f)
kh <- kupiec(x_h, NB4, p0); ch <- christoffersen(ih[bt], x_h, NB4, p0)
kr <- kupiec(x_r, NB4, p0); cr <- christoffersen(ir[bt], x_r, NB4, p0)
kg <- kupiec(x_g, NB4, p0); cg <- christoffersen(ig[bt], x_g, NB4, p0)
kf <- kupiec(x_f, NBF, p0)
ES_BT_Z2 <- sum(L[bt] * ih[bt] / eh[bt]) / (NB4 * (1 - ALFA4)) - 1
RET_ACUM <- prod(1 + r4) - 1
RET_ACUM_MERCADO <- prod(1 + rm4) - 1
BETA_MERCADO <- cov(r4, rm4) / var(rm4)
VAR_HIST_ACTIVO <- quantile(rm4 - r4, ALFA4, names = FALSE)
riesgo <- data.frame(
  metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
              "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
              "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND",
              "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM", "KUPIEC_PVALOR_GARCH",
              "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS", "ES_BT_Z2",
              "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, z4 * sqrt(s2r[n4 + 1]), z4 * sqrt(s2g[n4 + 1]),
            if (n4 >= 2 * V4) sqrt(s2r[n4 + 1]) * quantile(e_[(n4 - V4 + 1):n4], ALFA4, names = FALSE) else NA,
            n4, RET_ACUM, NB4, x_h, x_n, x_r, x_g, kh["LR"], kh["p"], ch["LR_ind"], ch["p_ind"], ch["LR_cc"],
            ch["p_cc"], kr["p"], cr["p_cc"], kg["p"], cg["p_cc"], NBF, x_f, kf["p"], ES_BT_Z2,
            RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO))
escribir(data.frame(metrica = riesgo$metrica, valor = fm(riesgo$valor)), sal_f("riesgo_D4.csv"))
bt_out <- data.frame(fecha = txt_fecha(f4[bt]), perdida = fm(L[bt]), var_hist = fm(vh[bt]), es_hist = fm(eh[bt]),
                     var_normal = fm(vn[bt]), var_rm = fm(vr[bt]), var_garch = fm(vg[bt]), var_fhs = fm(vf[bt]),
                     incumpl_hist = ih[bt], incumpl_normal = inn[bt], incumpl_rm = ir[bt], incumpl_garch = ig[bt],
                     incumpl_fhs = iff[bt])
bt_out$var_fhs[is.na(vf[bt])] <- ""; bt_out$incumpl_fhs[is.na(vf[bt])] <- NA
write.table(bt_out, sal_f("backtest_D4.csv"), sep = ",", row.names = FALSE, quote = FALSE, na = "")
avisar("pieza D4 lista: n = ", n4, " días, VaR histórico = ", signif(VAR_HIST, 5))

# ============================================================================
# 5. PIEZA D5: curva, opciones y bonos (parametros_D5.csv)
# ============================================================================
# 5.1 curva de tasas
tas <- leer_texto(ruta("tasas_mercado.csv"))
if (attr(tas, "comentarios") > 0)
  anotar("tasas_mercado.csv", "Primera línea es una nota del proveedor (dice que todas son continuas: es falso)",
         attr(tas, "comentarios"), "Se salta la nota; manda la columna convencion")
FILAS_TASAS <- nrow(tas)
tas$inst <- toupper(gsub("[[:space:]]+", "", tas$instrumento))
tas$ver  <- a_numero(tas$version); tas$ver[is.na(tas$ver)] <- -Inf
tas$orden <- seq_len(nrow(tas))
tas  <- tas[order(tas$inst, tas$ver, tas$orden), ]
keep <- !duplicated(tas$inst, fromLast = TRUE)
anotar("tasas_mercado.csv", "Instrumentos repetidos: filas con version antigua", sum(!keep), "Vale la version más alta")
tas  <- tas[keep, ]
ok_e <- normalizar(tas$estado) == "ok"
anotar("tasas_mercado.csv", "Cotizaciones que no están en estado ok (stale)", sum(!ok_e), "No se usan")
tas  <- tas[ok_e, ]
unid <- normalizar(tas$unidad); es_dia <- grepl("^d", unid); es_mes <- grepl("^m", unid)
plazo <- a_numero(tas$plazo)
m_anos <- ifelse(es_dia, plazo / 365, ifelse(es_mes, plazo / 12, plazo))
anotar("tasas_mercado.csv", "Plazos en días / meses (no en años)", sprintf("%d / %d", sum(es_dia), sum(es_mes)),
       "m = días/365, meses/12")
tasa_txt <- tas$tasa; tasa <- a_numero(tasa_txt)
seguro <- grepl("%", tasa_txt, fixed = TRUE) | abs(tasa) > 0.2
en_pct <- seguro
for (iter in 1:3) {
  fr <- abs(ifelse(en_pct, tasa / 100, tasa))
  for (i in which(!seguro & is.finite(tasa) & tasa != 0)) {
    otros <- setdiff(which(is.finite(fr) & fr > 0 & is.finite(m_anos)), i)
    if (length(otros) < 2) next
    vec <- otros[order(abs(log(m_anos[otros]) - log(m_anos[i])))][seq_len(min(4, length(otros)))]
    ref <- median(fr[vec])
    en_pct[i] <- abs(log(abs(tasa[i]) / 100) - log(ref)) < abs(log(abs(tasa[i])) - log(ref))
  }
}
tasa <- ifelse(en_pct, tasa / 100, tasa)
anotar("tasas_mercado.csv", "Tasas en % mezcladas con tasas en fracción", sum(en_pct), "Se pasan a fracción")
conv <- normalizar(tas$convencion)
es_con <- grepl("contin", conv); es_sem <- grepl("semest", conv) | grepl("nominal", conv); es_efe <- !es_con & !es_sem
z_obs <- ifelse(es_con, tasa, ifelse(es_sem, 2 * log(1 + tasa / 2), log(1 + tasa)))
anotar("tasas_mercado.csv", "Convenciones distintas (continua / efectiva anual / nominal semestral)",
       sprintf("%d / %d / %d", sum(es_con), sum(es_efe), sum(es_sem)), "Todas se pasan a tasa cero continua")
usar <- is.finite(m_anos) & m_anos > 0 & is.finite(z_obs)
escribir(data.frame(instrumento = tas$inst, plazo_anos = fm(m_anos), tasa_original = tasa_txt,
                    convencion = tas$convencion, en_porcentaje = as.integer(en_pct), z_continua = fm(z_obs),
                    usada = as.integer(usar)), lim_f("tasas_limpias.csv"))
m_obs <- m_anos[usar]; z_o <- z_obs[usar]
f1 <- function(m, tau) (1 - exp(-m / tau)) / (m / tau)
X_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
mejor <- list(ssr = Inf)
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
  fit <- lm.fit(X_nss(m_obs, t1, t2), z_o); ssr <- sum(fit$residuals^2)
  if (ssr < mejor$ssr) mejor <- list(ssr = ssr, b = fit$coefficients, t1 = t1, t2 = t2)
}
B <- unname(mejor$b); B[is.na(B)] <- 0; TAU1 <- mejor$t1; TAU2 <- mejor$t2
z_nss <- function(m) { m <- pmax(m, 1e-10)
  B[1] + B[2] * f1(m, TAU1) + B[3] * (f1(m, TAU1) - exp(-m / TAU1)) + B[4] * (f1(m, TAU2) - exp(-m / TAU2)) }
NSS_RMSE_PB <- sqrt(mejor$ssr / length(z_o)) * 1e4
R_T <- z_nss(TM)

# 5.2 bonos
bon <- leer_texto(ruta("bonos_fondo.csv"))
bon$venc_d <- a_fecha(bon$vencimiento); bon$nominal <- a_numero(bon$nominal_usd_mm)
bon$cupon <- a_numero(bon$cupon_anual_pct)
fq <- normalizar(bon$frecuencia); bon$frec <- a_numero(fq)
bon$frec[is.na(bon$frec) & grepl("^anual|^annual", fq)] <- 1
bon$frec[is.na(bon$frec) & grepl("semest|semi", fq)] <- 2
bon$frec[is.na(bon$frec) & grepl("trimest|quarter", fq)] <- 4
bon$frec[is.na(bon$frec) & grepl("mensual|month", fq)] <- 12
vig <- !is.na(bon$venc_d) & bon$venc_d > FECHA_VAL
anotar("bonos_fondo.csv", "Bonos ya vencidos a la fecha de valoración", sum(!vig),
       paste("Solo se valoran los vigentes.", paste(bon$bono[!vig], collapse = " ")))
bv <- bon[vig, ]
escribir(data.frame(bono = bv$bono, nominal_usd_mm = fm(bv$nominal), cupon_anual_pct = fm(bv$cupon),
                    frecuencia = bv$frec, vencimiento = txt_fecha(bv$venc_d)), lim_f("bonos_vigentes.csv"))
flujos <- do.call(rbind, lapply(seq_len(nrow(bv)), function(i) {
  b <- bv[i, ]; paso <- 12 / b$frec
  kk <- 0:ceiling((b$venc_d - FECHA_VAL) / 365 * b$frec + 2)
  fe <- sumar_meses(b$venc_d, -kk * paso); fe <- fe[fe > FECHA_VAL]
  cf <- rep(b$nominal * b$cupon / 100 / b$frec, length(fe)); cf[fe == b$venc_d] <- cf[fe == b$venc_d] + b$nominal
  data.frame(bono = b$bono, fecha = fe, t = (fe - FECHA_VAL) / 365, cf = cf)
}))
valor_bonos <- function(h) sum(flujos$cf * exp(-(z_nss(flujos$t) + h) * flujos$t))
V0 <- valor_bonos(0); hh <- 1e-4; Vm <- valor_bonos(-hh); Vp <- valor_bonos(hh)
DURACION_MOD <- (Vm - Vp) / (2 * V0 * hh)
CONVEXIDAD   <- (Vp + Vm - 2 * V0) / (V0 * hh^2)
DV01 <- (Vm - Vp) / 2
dy <- SHOCK_PB / 1e4
CAMBIO_SHOCK_REAL <- valor_bonos(dy) / V0 - 1
CAMBIO_SHOCK_DURACION <- -DURACION_MOD * dy
CAMBIO_SHOCK_DUR_CONV <- -DURACION_MOD * dy + 0.5 * CONVEXIDAD * dy^2

# 5.3 subyacente: retornos de PRECIO de la cartera desde inicio hasta fecha_valoracion
sel5 <- dias >= INICIO5 & dias <= FECHA_VAL
r5 <- rpre_d[sel5]; d5 <- div_d[sel5]; n5 <- length(r5)
anotar("bases del D4", "Datos posteriores a la fecha de valoración del D5", sum(dias > FECHA_VAL),
       "En la pieza D5 solo se usa información hasta fecha_valoracion")
Q_DIV <- log(1 + sum(tail(d5, 252)))
SIGMA_HIST <- sd(tail(r5, V5)) * sqrt(252)
s2r5 <- s2g5 <- rep(NA_real_, n5 + 1)
s2r5[V5 + 1] <- s2g5[V5 + 1] <- var(r5[1:V5])
om5 <- (1 - GA5 - GB5) * s2r5[V5 + 1]
for (t in (V5 + 2):(n5 + 1)) {
  s2r5[t] <- LAMBDA5 * s2r5[t - 1] + (1 - LAMBDA5) * r5[t - 1]^2
  s2g5[t] <- om5 + GA5 * r5[t - 1]^2 + GB5 * s2g5[t - 1]
}
SIGMA_EWMA <- sqrt(252 * s2r5[n5 + 1])
pers <- GA5 + GB5; VL <- om5 / (1 - pers)
SIGMA_GARCH_T <- sqrt(252 * mean(VL + pers^(0:(H5 - 1)) * (s2g5[n5 + 1] - VL)))
sig <- SIGMA_GARCH_T; q <- Q_DIV; rr <- R_T

# 5.4 opciones
bs <- function(S, K, Tm, r, q, s, tipo = "put") {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * Tm) / (s * sqrt(Tm)); d2 <- d1 - s * sqrt(Tm)
  if (tipo == "call") S * exp(-q * Tm) * pnorm(d1) - K * exp(-r * Tm) * pnorm(d2)
  else K * exp(-r * Tm) * pnorm(-d2) - S * exp(-q * Tm) * pnorm(-d1)
}
BS_PUT  <- bs(S0, K, TM, rr, q, sig, "put")
BS_CALL <- bs(S0, K, TM, rr, q, sig, "call")
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q * TM) - K * exp(-rr * TM))
dt <- TM / NB; u <- exp(sig * sqrt(dt)); d <- 1 / u; pq <- (exp((rr - q) * dt) - d) / (u - d)
ST <- S0 * u^(NB:0) * d^(0:NB)
BIN_PUT <- exp(-rr * TM) * sum(exp(lchoose(NB, 0:NB) + (NB:0) * log(pq) + (0:NB) * log(1 - pq)) * pmax(K - ST, 0))
set.seed(SEMILLA); Z <- rnorm(N_MC / 2)
dr <- (rr - q - sig^2 / 2) * TM; vo <- sig * sqrt(TM)
pp_ <- (pmax(K - S0 * exp(dr + vo * Z), 0) + pmax(K - S0 * exp(dr - vo * Z), 0)) / 2
MC_PUT <- exp(-rr * TM) * mean(pp_); MC_SE <- exp(-rr * TM) * sd(pp_) / sqrt(N_MC / 2)
d1_ <- (log(S0 / K) + (rr - q + sig^2 / 2) * TM) / (sig * sqrt(TM)); d2_ <- d1_ - sig * sqrt(TM)
PUT_DELTA <- exp(-q * TM) * (pnorm(d1_) - 1)
PUT_GAMMA <- exp(-q * TM) * dnorm(d1_) / (S0 * sig * sqrt(TM))
PUT_VEGA  <- S0 * exp(-q * TM) * dnorm(d1_) * sqrt(TM) / 100
PROB_EJERCICIO <- pnorm(-d2_)
BS_PUT_SIGMA_HIST <- bs(S0, K, TM, rr, q, SIGMA_HIST, "put")
BS_PUT_SIGMA_EWMA <- bs(S0, K, TM, rr, q, SIGMA_EWMA, "put")
PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(rr * TM)) / S0
f_col <- function(Kc) bs(S0, Kc, TM, rr, q, sig, "call") - BS_PUT
COLLAR_K_CALL <- if (f_col(S0) > 0) {
  sup <- S0 * 2; while (f_col(sup) > 0 && sup < S0 * 1e3) sup <- sup * 2
  uniroot(f_col, c(S0, sup), tol = 1e-12)$root
} else NA_real_
res5 <- data.frame(
  metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T", "N_DIAS_HIST",
              "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T", "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT",
              "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO", "BS_PUT_SIGMA_HIST",
              "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL", "N_BONOS_VIGENTES", "VALOR_BONOS",
              "DURACION_MOD", "CONVEXIDAD", "DV01", "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(B, TAU1, TAU2, NSS_RMSE_PB, R_T, n5, Q_DIV, SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T, BS_PUT, BS_CALL,
            PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA, PUT_VEGA, PROB_EJERCICIO, BS_PUT_SIGMA_HIST,
            BS_PUT_SIGMA_EWMA, PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL, nrow(bv), V0, DURACION_MOD, CONVEXIDAD, DV01,
            CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION, CAMBIO_SHOCK_DUR_CONV))
escribir(data.frame(metrica = res5$metrica, valor = fm(res5$valor)), sal_f("resultados_D5.csv"))
avisar("pieza D5 lista: r = ", signif(R_T, 5), ", put = ", signif(BS_PUT, 5), ", bonos = ", signif(V0, 5))

# ============================================================================
# 6. PIEZA D6: habilidad o suerte y validación de volatilidad (parametros_D6.csv)
# ============================================================================
sel6 <- dias >= INICIO6
f6 <- dias[sel6]; r6 <- rtot_d[sel6]; rm6 <- rm_d[sel6]; NT <- length(r6)
dm <- f6 <= FIN_EST; n6 <- sum(dm); fmo <- which(!dm)
# tasa libre de riesgo (tbill_3m.csv)
lt <- readLines(ruta("tbill_3m.csv"), warn = FALSE, encoding = "UTF-8")
lt <- sub("^\xef\xbb\xbf", "", lt, useBytes = TRUE)
lt <- lt[nzchar(trimws(lt)) & !grepl("^[[:space:]]*#", lt)]
sep_tb <- if (grepl(";", lt[1], fixed = TRUE)) ";" else if (grepl("\t", lt[1], fixed = TRUE)) "\t" else ","
cab_tb <- !grepl("^[[:space:]\"]*[0-9]", lt[1])
tb <- read.table(text = lt, sep = sep_tb, header = cab_tb, colClasses = "character", quote = "\"",
                 comment.char = "", na.strings = character(0), strip.white = TRUE, fill = TRUE)
f_txt <- trimws(tb[[1]]); v_txt <- trimws(tb[[2]])
dtb3 <- a_numero(v_txt)
fecha_tbill <- function(x) {
  out <- rep(NA_integer_, length(x))
  iso <- grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}", x)
  if (any(iso)) out[iso] <- as.integer(as.Date(gsub("[/.]", "-", substr(x[iso], 1, 10))))
  cmp <- grepl("^[0-9]{8}$", x)
  if (any(cmp)) out[cmp] <- as.integer(as.Date(x[cmp], format = "%Y%m%d"))
  otr <- !iso & !cmp & grepl("^[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{2,4}", x)
  if (any(otr)) {
    p <- strsplit(gsub("[-.]", "/", substr(x[otr], 1, 10)), "/", fixed = TRUE)
    a <- as.integer(vapply(p, `[`, "", 1)); b <- as.integer(vapply(p, `[`, "", 2))
    yy <- as.integer(vapply(p, `[`, "", 3)); yy <- ifelse(yy < 100, 2000 + yy, yy)
    dia_mes <- any(a > 12, na.rm = TRUE) && !any(b > 12, na.rm = TRUE)   # sin evidencia: mes/día (FRED)
    mes <- if (dia_mes) b else a; dia <- if (dia_mes) a else b
    out[otr] <- as.integer(as.Date(sprintf("%04d-%02d-%02d", yy, mes, dia), optional = TRUE))
  }
  out
}
fe_tb <- fecha_tbill(f_txt)
anotar("tbill_3m.csv", "Fechas en formato de EE.UU. mes/día/año y filas desordenadas", nrow(tb),
       "Se leen como mes/día/año y se ordenan")
anotar("tbill_3m.csv", "Días sin dato (marcados con '.')", sum(!is.finite(dtb3)), "Se tratan como faltantes")
anotar("tbill_3m.csv", "Tasa en % anual (no en fracción)", sum(is.finite(dtb3)), "rf = DTB3/100/252")
okt <- !is.na(fe_tb) & is.finite(dtb3)
tbv <- data.frame(fecha = fe_tb[okt], tasa = dtb3[okt], orden = which(okt))
tbv <- tbv[order(tbv$fecha, tbv$orden), ]; tbv <- tbv[!duplicated(tbv$fecha, fromLast = TRUE), ]
pos <- findInterval(f6, tbv$fecha)
tasa_usada <- ifelse(pos > 0, tbv$tasa[pmax(pos, 1L)], tbv$tasa[1])
anotar("tbill_3m.csv", "Días del fondo (desde inicio D6) sin cotización válida ese día", sum(!(f6 %in% tbv$fecha)),
       "Se usa la última cotización válida en o antes de la fecha")
escribir(data.frame(fecha = txt_fecha(tbv$fecha), dtb3_pct = fm(tbv$tasa)), lim_f("tbill_3m_limpia.csv"))
rf <- tasa_usada / 100 / 252
# 6.1 habilidad o suerte (dentro de muestra)
e  <- (r6 - rf)[dm]; em <- (rm6 - rf)[dm]
MEDIA_EXCESO <- mean(e)
T_CLASICO <- MEDIA_EXCESO / (sd(e) / sqrt(n6))
NW_LAGS <- floor(4 * (n6 / 100)^(2 / 9))
w_nw <- if (NW_LAGS > 0) 1 - (1:NW_LAGS) / (NW_LAGS + 1) else numeric(0)
ec <- e - MEDIA_EXCESO
gam <- function(x, j) sum(x[(j + 1):n6] * x[1:(n6 - j)]) / n6
V_nw <- gam(ec, 0) + if (NW_LAGS > 0) 2 * sum(w_nw * vapply(1:NW_LAGS, function(j) gam(ec, j), 0)) else 0
T_NW <- MEDIA_EXCESO / sqrt(V_nw / n6)
Xr <- cbind(1, em); XtXi <- solve(crossprod(Xr))
bh <- drop(XtXi %*% crossprod(Xr, e)); uu <- drop(e - Xr %*% bh)
ALFA_ANUAL <- 252 * bh[1]; BETA <- bh[2]
se_cl <- sqrt(diag(sum(uu^2) / (n6 - 2) * XtXi))
Xu <- Xr * uu; S <- crossprod(Xu)
if (NW_LAGS > 0) for (j in 1:NW_LAGS) {
  G <- crossprod(Xu[(j + 1):n6, , drop = FALSE], Xu[1:(n6 - j), , drop = FALSE]); S <- S + w_nw[j] * (G + t(G))
}
se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))
T_ALFA_CLASICO <- bh[1] / se_cl[1]; T_ALFA_NW <- bh[1] / se_nw[1]; T_BETA_NW <- bh[2] / se_nw[2]
# 6.2 GARCH(1,1) por grilla (dentro de muestra, media cero, sobre r)
r_is <- r6[dm]; s0 <- var(r_is)
logver <- function(a, b, x) {
  om <- (1 - a - b) * s0; s2 <- rep(s0, length(a)); ll <- numeric(length(a))
  for (t in seq_along(x)) {
    if (t > 1) s2 <- om + a * x[t - 1]^2 + b * s2
    ll <- ll - 0.5 * (log(2 * pi) + log(s2) + x[t]^2 / s2)
  }
  ll
}
grid <- expand.grid(jb = 50:98, ia = 1:30)[, c("ia", "jb")]
grid <- grid[grid$ia + grid$jb < 99.5, ]
ll_g <- logver(grid$ia / 100, grid$jb / 100, r_is); kb <- which.max(ll_g)
GARCH_ALFA <- grid$ia[kb] / 100; GARCH_BETA <- grid$jb[kb] / 100
GARCH_LOGVER <- ll_g[kb]; LOGVER_D4 <- logver(GA6, GB6, r_is)
s2 <- s0; LOGVER_RM <- 0
for (t in seq_along(r_is)) {
  if (t > 1) s2 <- LAMBDA6 * s2 + (1 - LAMBDA6) * r_is[t - 1]^2
  LOGVER_RM <- LOGVER_RM - 0.5 * (log(2 * pi) + log(s2) + r_is[t]^2 / s2)
}
# 6.3 validación fuera de muestra (pronóstico de t solo con datos hasta t-1)
om_g <- (1 - GARCH_ALFA - GARCH_BETA) * s0
h_rm <- h_g <- numeric(NT + 1); h_rm[1] <- h_g[1] <- s0
for (t in 2:(NT + 1)) {
  h_rm[t] <- LAMBDA6 * h_rm[t - 1] + (1 - LAMBDA6) * r6[t - 1]^2
  h_g[t]  <- om_g + GARCH_ALFA * r6[t - 1]^2 + GARCH_BETA * h_g[t - 1]
}
h_h <- rep(NA_real_, NT)
for (t in fmo) if (t > 2) h_h[t] <- var(r6[max(1, t - V6):(t - 1)])
qlike <- function(h) mean(log(h[fmo]) + r6[fmo]^2 / h[fmo])
QLIKE_HIST <- qlike(h_h); QLIKE_EWMA <- qlike(h_rm); QLIKE_GARCH <- qlike(h_g)
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))
INC_G <- sum(-r6[fmo] > qnorm(ALFA6) * sqrt(h_g[fmo]))
res6 <- data.frame(
  metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO",
              "T_ALFA_NW", "T_BETA_NW", "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA",
              "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH",
              "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE"),
  valor = c(n6, MEDIA_EXCESO, T_CLASICO, NW_LAGS, T_NW, ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW,
            GARCH_ALFA, GARCH_BETA, GARCH_ALFA + GARCH_BETA, log(0.5) / log(GARCH_ALFA + GARCH_BETA),
            GARCH_LOGVER, LOGVER_D4, LOGVER_RM, length(fmo), QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO,
            INC_G, kupiec(INC_G, length(fmo), 1 - ALFA6)["p"], sqrt(252 * h_g[NT + 1])))
escribir(data.frame(metrica = res6$metrica, valor = fm(res6$valor)), sal_f("resultados_D6.csv"))
avisar("pieza D6 lista: GARCH (", GARCH_ALFA, ", ", GARCH_BETA, "), mejor modelo = ", MEJOR_MODELO)

# ============================================================================
# 7. resultados_E3.csv: las 30 métricas en el orden de metricas_E3.csv
# ============================================================================
todas <- c(setNames(riesgo$valor, riesgo$metrica), setNames(res5$valor, res5$metrica),
           setNames(res6$valor, res6$metrica))
orden <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
           "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO", "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT",
           "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
           "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST",
           "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
f_met <- file.path(DATOS, "metricas_E3.csv")
if (file.exists(f_met)) {                                   # si viene metricas_E3.csv, manda su orden
  o2 <- trimws(read.csv(f_met, colClasses = "character")[[1]])
  if (all(o2 %in% names(todas))) orden <- o2
}
escribir(data.frame(metrica = orden, valor = fm(todas[orden])), sal_f("resultados_E3.csv"))
bit <- do.call(rbind, bitacora)
write.csv(bit, sal_f("calidad_datos_E3.csv"), row.names = FALSE)

cat("\n==== resultados_E3.csv (RUT ", RUT, ") ====\n", sep = "")
cat(sprintf("%-18s %s\n", orden, format(signif(todas[orden], 8), scientific = FALSE, drop0trailing = TRUE)), sep = "")
cat("\n==== Problemas encontrados en los datos (calidad_datos_E3.csv) ====\n")
cat(sprintf("%-26s %-8s %s\n", bit$archivo, bit$cantidad, bit$problema), sep = "")
avisar("listo. Salidas en: ", SALIDA)
