# ----------------------------------------------------------------------------- #
#           Código que genera los datos como insumos a los modelos del artículo #
#          Carlos Eduardo Gonzalez y Juan Camilo Ordoñez Dueñas                 #
#             c.e.gonzalez@cgiar.org |  j.c.ordonez@cgiar.org                   #
# ----------------------------------------------------------------------------- #


# ------------------------------------------------------------ #
#                  DIRECTORIO, PAQUETES Y FUNCIONES            #
# ------------------------------------------------------------ #


setwd("C:/Users/JCORDONEZ/Downloads/Prueba/");library(readxl); library(data.table)

# Opciones para una correcta descarga
options(timeout = max(1800, getOption("timeout")), stringsAsFactors = FALSE, HTTPUserAgent = "Mozilla/5.0 (replication package; R download.file)")
RAW <- "raw"; OUT <- "data_rebuilt"; for (d in c(RAW, OUT)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# fechas de corte y mes base de los precios reales
FIN_PRECIOS <- "2026-10"; FIN_INSUMOS <- "2026-09"; MES_REAL <- "2026-09"; IPC_ULTIMO <- "nov2026"

# el banco mundial cambia este link cada mes. copiar el de "Monthly prices" en worldbank.org/en/research/commodity-markets si falla este
CMO_URL <- "https://thedocs.worldbank.org/en/doc/74e8be41ceb20fa0da750cda2f6b9e4e-0050012026/related/CMO-Historical-Data-Monthly.xlsx"

# redondeos: los archivos originales se hicieron con dos herramientas y para que el ultimo digito coincida
round_half_up <- function(x, d = 0) floor(x * 10^d + 0.5) / 10^d
np_round <- function(x, d = 0) { m <- 10^d; r <- x * m; f <- floor(r); g <- r - f; ifelse(g > 0.5, f + 1, ifelse(g < 0.5, f, ifelse(f %% 2 == 0, f, f + 1))) / m }
kahan <- function(v) { s <- 0; comp <- 0; for (x in v) { y <- x - comp; t <- s + y; comp <- (t - s) - y; s <- t }; s }

# numeros con punto de miles y coma decimal ("9.000", "12,5")
num <- function(x) { x <- trimws(as.character(x)); miles <- grepl("^[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?$", x); x[miles] <- gsub(".", "", x[miles], fixed = TRUE); suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE))) }

# fechas en serial de excel, d/m/aaaa, d/m/aa o aaaa-mm-dd
fecha_excel <- function(x) {
  x <- trimws(as.character(x)); out <- rep(as.Date(NA), length(x)); s <- suppressWarnings(as.numeric(x)); i <- !is.na(s) & s > 20000; out[i] <- as.Date(s[i], origin = "1899-12-30")
  j <- !i & grepl("^\\d{1,2}/\\d{1,2}/\\d{4}", x); out[j] <- as.Date(substr(x[j], 1, 10), "%d/%m/%Y")
  k <- !i & !j & grepl("^\\d{1,2}/\\d{1,2}/\\d{2}$", x); out[k] <- as.Date(x[k], "%d/%m/%y")
  l <- !i & !j & !k & grepl("^\\d{4}-\\d{2}-\\d{2}", x); out[l] <- as.Date(substr(x[l], 1, 10)); out}

# Definir meses y funciones para lectura de formatos
MESES <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6, julio = 7, agosto = 8, septiembre = 9, octubre = 10, noviembre = 11, diciembre = 12)
MMM <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
sin_tilde <- function(x) iconv(x, "UTF-8", "ASCII//TRANSLIT")
meses_seq <- function(ini, fin) format(seq(as.Date(paste0(ini, "-01")), as.Date(paste0(fin, "-01")), by = "month"), "%Y-%m")
escribir <- function(x, file) { fwrite(x, file.path(OUT, file), bom = FALSE); invisible(x) }
leer_hoja <- function(f, sheet) as.data.table(suppressMessages(read_excel(f, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal")))

# primera fila que tiene todas las etiquetas dadas (los excel del dane traen titulos arriba)
fila_encabezado <- function(d, ...) { pats <- c(...); which(apply(d, 1, function(r) all(vapply(pats, function(p) any(grepl(p, trimws(r), ignore.case = TRUE)), TRUE))))[1] }

# descarga solo si el archivo no esta en raw/; el dane responde 429 si se le pide muy rapido, por eso las pausas
obtener <- function(url, file, sleep = 2) {
  dest <- file.path(RAW, file); if (file.exists(dest) && file.size(dest) > 0) return(invisible(dest)); dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  for (k in 1:4) { ok <- tryCatch({ utils::download.file(url, dest, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok && file.size(dest) > 0) break; unlink(dest); Sys.sleep(20 * k) }
  if (!file.exists(dest)) stop("No se pudo bajar ", url, call. = FALSE); Sys.sleep(sleep); invisible(dest)
}

# api de datos abiertos en csv
socrata <- function(id, where, file) obtener(sprintf("https://www.datos.gov.co/resource/%s.csv?$where=%s&$limit=500000", id, utils::URLencode(where, reserved = TRUE)), file)


# ------------------------------------------------------------ #
#                        ARCHIVOS CRUDOS                       #
# ------------------------------------------------------------ #
# Descarga losa arcivos y los guarda en las carepta raw        #
# ------------------------------------------------------------ #


# Link del Dane
DANE <- "https://www.dane.gov.co/files"

# DESCARGA precios mayoristas
f_precios <- c(sprintf("%s/investigaciones/agropecuario/sipsa/series-historicas/series-historicas-precios-mayoristas-%d.xlsx", DANE, 2018:2022),
               sprintf("%s/operaciones/SIPSA/anex-SIPSA-SerieHistoricaMayorista-%s.xlsx", DANE, c("Dic2023", "2024", "2025", "2026")))
for (u in f_precios) obtener(u, file.path("sipsa_precios", basename(u)))

#DESCARGA insumos
obtener(sprintf("%s/operaciones/SIPSA/anex-SIPSAInsumos-SeriesHistoricasDep-2018-2026.xlsx", DANE), "sipsa_insumos/anex-SIPSAInsumos-SeriesHistoricasDep-2018-2026.xlsx")

# Decarga IPC
obtener(sprintf("%s/operaciones/IPC/%s/anex-IPC-Indices-%s.xlsx", DANE, IPC_ULTIMO, IPC_ULTIMO), "ipc/anex-IPC-Indices.xlsx")

# ipc por subclase: un anexo por mes hasta 2023 y uno por año desde 2024
url_ipc_mes <- function(y, m) { mm <- MMM[m]; yy <- substr(y, 3, 4)
if (y < 2023 || (y == 2023 && m <= 4)) sprintf("%s/investigaciones/boletines/ipc/anexo_ipc_%s%s.xlsx", DANE, mm, yy) else sprintf("%s/operaciones/IPC/anex-IPC-%s%d.xlsx", DANE, mm, y) }
for (y in 2019:2023) for (m in 1:12) obtener(url_ipc_mes(y, m), sprintf("ipc/subclases_%d_%02d.xlsx", y, m), sleep = 3)
anio_ipc <- as.integer(substr(IPC_ULTIMO, 4, 7));for (y in 2024:anio_ipc) { mm <- if (y < anio_ipc) paste0("dic", y) else IPC_ULTIMO
obtener(sprintf("%s/operaciones/IPC/%s/anex-IPC-subclases-ingresos-total-%s.xlsx", DANE, mm, mm), sprintf("ipc/subclases_anual_%d.xlsx", y), sleep = 3) }

# banco mundial, trm, eva, calendario y divipola
obtener(CMO_URL, "banco_mundial/CMO-Historical-Data-Monthly.xlsx"); obtener("https://www.datos.gov.co/resource/32sa-8pi3.csv?$limit=50000", "trm/trm_32sa-8pi3.csv")
socrata("2pnw-mmge", "cultivo='FRIJOL'", "eva/eva_2006_2018_frijol.csv"); socrata("uejq-wxrr", "cultivo='Frijol'", "eva/eva_2019_2025_frijol.csv")
socrata("6nv9-uruw", "cultivo='Frijol'", "eva/calendario_6nv9-uruw_frijol.csv"); obtener("https://www.datos.gov.co/resource/gdxc-w37w.csv?$limit=5000", "divipola/divipola_gdxc-w37w.csv")

# microdatos de abastecimiento, un archivo por año
url_abas <- function(y) if (y <= 2023) sprintf("%s/investigaciones/agropecuario/sipsa/series-historicas/microdato-abastecimiento-%d.xlsx", DANE, y) else
  sprintf("%s/operaciones/SIPSA/anex-Microdato-abastecimiento-%d.xlsx", DANE, y)
anios_abas <- 2018:as.integer(substr(FIN_PRECIOS, 1, 4));for (y in anios_abas) obtener(url_abas(y), sprintf("sipsa_abastecimiento/microdato-abastecimiento-%d.xlsx", y), sleep = 5)


# ------------------------------------------------------------ #
#                    PRECIOS MAYORISTAS (SIPSA)                #
# ------------------------------------------------------------ #
# Genera  los precios mayoritas promedios mensuales            #
# ------------------------------------------------------------ #


#  lee todas las hojas de un anexo y deja mes, producto, mercado y precio
leer_precios <- function(f) {out <- list()
for (sh in excel_sheets(f)) {if (tolower(sin_tilde(sh)) %in% c("indice", "fuentes", "cpc")) next
  d <- leer_hoja(f, sh); hr <- fila_encabezado(d, "^Fecha$", "^Producto$"); if (is.na(hr)) next
  h <- trimws(unlist(d[hr])); d <- d[-(1:hr)]
  x <- data.table(fecha = d[[which(h == "Fecha")[1]]], grupo = d[[which(h == "Grupo")[1]]], producto = trimws(d[[which(h == "Producto")[1]]]),
                  mercado = d[[which(h %in% c("Mercado", "Fuente"))[1]]], precio = suppressWarnings(as.numeric(d[[grep("^Precio", h)[1]]])))
  x <- x[!is.na(fecha) & !is.na(producto) & !is.na(precio)]; x[, mes := format(fecha_excel(fecha), "%Y-%m")]; out[[sh]] <- x[!is.na(mes), .(mes, grupo, producto, mercado, precio)]}
rbindlist(out)
}


# promedio mensual por producto y mercado
P <- rbindlist(lapply(list.files(file.path(RAW, "sipsa_precios"), "\\.xlsx$", full.names = TRUE), leer_precios))
P <- P[, .(precio = mean(precio)), by = .(mes, grupo, producto, mercado)][, .(precio = mean(precio)), by = .(mes, producto, mercado)]
FRIJOL <- c("Fríjol cargamanto rojo", "Fríjol bolón", "Fríjol nima calima", "Fríjol Zaragoza", "Fríjol calima", "Fríjol cargamanto blanco","Fríjol cabeza negra nacional", "Fríjol palomito importado", "Fríjol radical", "Fríjol cabeza negra importado", "Fríjol Uribe rosado")
b1p <- P[producto %in% FRIJOL & mes <= FIN_PRECIOS][order(mes, producto, mercado)]; escribir(b1p, "b1_precios_frijol_mercado.csv")


# ------------------------------------------------------------ #
#                 PRECIOS DE FERTILIZANTE (SIPSA-I)            #
# ------------------------------------------------------------ #

# hoja 1.3: precio por departamento y marca; solo DAP 18-46-0 y 10-30-10 en bulto de 50 kg
d <- leer_hoja(file.path(RAW, "sipsa_insumos/anex-SIPSAInsumos-SeriesHistoricasDep-2018-2026.xlsx"), "1.3")

hr <- fila_encabezado(d, "^A.o$", "^Mes$", "Precio"); h <- trimws(unlist(d[hr])); d <- d[-(1:hr)]; col <- function(p) d[[grep(p, h, ignore.case = TRUE)[1]]]

I <- data.table(anio = as.integer(col("^A.o$")), mes = MESES[tolower(trimws(col("^Mes$")))], cod_depto = sprintf("%02d", as.integer(col("^C.digo departamento"))),
                depto = trimws(col("^Nombre departamento")), nombre = trimws(col("^Nombre del producto")), articulo = trimws(col("^Art.culo")),
                casa_comercial = trimws(col("^Casa")), presentacion = trimws(col("^Presentaci")), precio = as.numeric(col("^Precio promedio")))

I <- I[presentacion == "50 kilogramos" & nombre %in% c("Fosfato Diamónico (DAP) 18-46-0", "10-30-10")]
I[, producto := ifelse(nombre == "10-30-10", "10-30-10", "DAP")]; I[, ym := sprintf("%d-%02d", anio, mes)]; I <- I[ym <= FIN_INSUMOS]

# el dane corrigio estos dos precios despues; se dejan los valores antes de la correción
I[anio == 2025 & mes == 9 & cod_depto == "52" & grepl("^Nitrosoil DAP", articulo), precio := 202700]
I[anio == 2025 & mes == 12 & cod_depto == "11" & articulo == "YaraMila Trefos 10-30-10", precio := 202750]

# round_half_up 
b1i <- I[, .(anio, mes, cod_depto, depto, producto, articulo, casa_comercial, precio_bulto_50kg = as.integer(round_half_up(precio)))]
escribir(b1i[order(anio, mes, producto, articulo, cod_depto)], "b1_insumos_departamento.csv")

# precio nacional = promedio de todos los deptos y marcas (antes de redondear)
fert_nac <- dcast(I[, .(p = round(mean(precio))), by = .(ym, producto)], ym ~ producto, value.var = "p")
setnames(fert_nac, c("ym", "DAP", "10-30-10"), c("mes", "dap", "f103010"), skip_absent = TRUE)


# ------------------------------------------------------------ #
#                 SERIES NACIONALES: IPC, TRM, PRECIOS         #
# ------------------------------------------------------------ #

# ipc total, dic-2018 = 100 (serie de empalme del dane)
d <- leer_hoja(file.path(RAW, "ipc/anex-IPC-Indices.xlsx"), 1); hr <- fila_encabezado(d, "^Mes$"); anios <- suppressWarnings(as.integer(unlist(d[hr])))
ipc <- rbindlist(lapply(which(!is.na(anios)), function(j) data.table(mes = sprintf("%d-%02d", anios[j], 1:12), ipc = as.numeric(unlist(d[(hr + 1):(hr + 12), ..j])))))[!is.na(ipc)]

# ipc de leguminosas secas (01170200) y maiz (01110600); en los anexos mensuales el indice esta dos celdas a la derecha del codigo
sub_mensual <- function(f, codes = c(legumbres = "01170200", maiz = "01110600")) {
  out <- setNames(rep(NA_real_, length(codes)), names(codes))
  for (sh in excel_sheets(f)) { m <- as.matrix(leer_hoja(f, sh))
  for (k in names(codes)) if (is.na(out[k])) { p <- which(trimws(m) == codes[k], arr.ind = TRUE); if (nrow(p)) out[k] <- as.numeric(m[p[1, 1], p[1, 2] + 2]) }
  if (all(!is.na(out))) break }
  out
}
sub_anual <- function(f, y, codes = c(legumbres = "01170200", maiz = "01110600")) {
  m <- as.matrix(leer_hoja(f, 1)); hr <- which(apply(m, 1, function(r) any(trimws(r) %in% "Enero")))[1]; cm <- match(tolower(trimws(m[hr, ])), names(MESES))
  rbindlist(lapply(names(codes), function(k) { r <- which(trimws(m[, 1]) == codes[k])[1]; j <- which(!is.na(cm)); data.table(mes = sprintf("%d-%02d", y, cm[j]), serie = k, valor = as.numeric(m[r, j])) }))[!is.na(valor)]
}
sub <- rbindlist(c(list(data.table(mes = "2018-12", serie = c("legumbres", "maiz"), valor = 100)),
                   lapply(list.files(file.path(RAW, "ipc"), "^subclases_\\d{4}_\\d{2}\\.xlsx$", full.names = TRUE), function(f) { v <- sub_mensual(f)
                   data.table(mes = sub("subclases_(\\d{4})_(\\d{2}).*", "\\1-\\2", basename(f)), serie = names(v), valor = unname(v)) }),
                   lapply(2024:anio_ipc, function(y) sub_anual(file.path(RAW, sprintf("ipc/subclases_anual_%d.xlsx", y)), y))))

sub <- dcast(sub, mes ~ serie, value.var = "valor"); setnames(sub, c("legumbres", "maiz"), c("ipc_legumbres", "ipc_maiz"))

# trm promedio de los registros diarios de cada mes
trm <- fread(file.path(RAW, "trm/trm_32sa-8pi3.csv"), colClasses = c(valor = "numeric", vigenciadesde = "character"))


trm_u <- trm[, .(trm = mean(valor)), by = .(mes = substr(vigenciadesde, 1, 7))]; trm <- trm_u[, .(mes, trm = round_half_up(trm + 1e-9, 2))]

# frijol nacional: media geometrica de 4 variedades (precio promedio entre mercados); bolon nacional y en popayan
VAR4 <- c("Fríjol bolón", "Fríjol cargamanto rojo", "Fríjol cargamanto blanco", "Fríjol calima")
nac_var <- P[producto %in% VAR4, .(p = round(mean(precio))), by = .(mes, producto)]
frijol4 <- nac_var[, .(frijol4 = round(exp(mean(log(p))), 2), n = .N), by = mes][n == 4, .(mes, frijol4)]
bolon <- P[producto == "Fríjol bolón", .(bolon = round(mean(precio))), by = mes]; bolon_pop <- P[producto == "Fríjol bolón" & grepl("^Popayán", mercado), .(bolon_popayan = round(mean(precio))), by = mes]

# arveja y maiz (series auxiliares)
aux <- merge(P[producto == "Arveja verde en vaina", .(arveja_vaina = round_half_up(mean(precio))), by = mes], P[producto == "Maíz blanco cáscara", .(maiz_blanco = round_half_up(mean(precio))), by = mes], all = TRUE)
aux <- aux[mes <= FIN_INSUMOS]
b1s <- data.table(mes = meses_seq("2018-01", FIN_PRECIOS)); for (x in list(ipc, trm, sub, fert_nac, frijol4, bolon, bolon_pop, aux)) b1s <- merge(b1s, x, by = "mes", all.x = TRUE)
setcolorder(b1s, c("mes", "ipc", "trm", "ipc_legumbres", "ipc_maiz", "dap", "f103010", "frijol4", "bolon", "bolon_popayan", "arveja_vaina", "maiz_blanco")); escribir(b1s, "b1_series_nacionales.csv")


# ------------------------------------------------------------ #
#              PANEL EVA Y MUNICIPIOS PRODUCTORES              #
# ------------------------------------------------------------ #

# eva 2006-2018 y 2019-2025, suma de subtipos (arbustivo, voluble...) por municipio y semestre
e1 <- fread(file.path(RAW, "eva/eva_2006_2018_frijol.csv"), colClasses = "character", encoding = "UTF-8")
e1 <- e1[, .(cod = sprintf("%05d", as.integer(c_d_mun)), dep = departamento, ano = as.integer(a_o), sem = substr(periodo, 5, 5), s = as.numeric(rea_sembrada_ha), c = as.numeric(rea_cosechada_ha), p = as.numeric(producci_n_t))]
e2raw <- fread(file.path(RAW, "eva/eva_2019_2025_frijol.csv"), colClasses = "character", encoding = "UTF-8")
e2 <- e2raw[, .(cod = c_digo_dane_municipio, dep = departamento, ano = as.integer(a_o), sem = substr(periodo, 5, 5), s = as.numeric(rea_sembrada), c = as.numeric(rea_cosechada), p = as.numeric(producci_n))]

# se quitan filas de subtipos sin area cosechada antes de sumar
E <- rbind(e1, e2)[!(c %in% 0), .(area_sembrada = sum(s, na.rm = TRUE), area_cosechada = sum(c, na.rm = TRUE), produccion_t = sum(p, na.rm = TRUE)), by = .(cod, dep, ano, sem)]

# se quitan rendimientos fuera de 0.1-6 t/ha
E[, rend := produccion_t / area_cosechada]; E <- E[area_sembrada > 0 & area_cosechada > 0 & produccion_t > 0 & rend > 0.1 & rend < 6]

# precios de referencia por semestre: promedio de ene-mar y jul-sep, en pesos de MES_REAL
# DAP internacional = banco mundial (usd/t) x trm, por bulto de 50 kg
d <- leer_hoja(file.path(RAW, "banco_mundial/CMO-Historical-Data-Monthly.xlsx"), "Monthly Prices")
hr <- which(apply(d, 1, function(r) any(trimws(r) %in% "DAP")))[1]; jd <- which(trimws(unlist(d[hr])) == "DAP")[1]
wb <- data.table(mes = sub("M", "-", d[[1]]), dap_usd = suppressWarnings(as.numeric(d[[jd]])))[grepl("^\\d{4}-\\d{2}$", mes) & !is.na(dap_usd)]

# trm_u sin redondear
ref <- ipc[mes == MES_REAL, ipc]; M <- Reduce(function(a, b) merge(a, b, by = "mes", all = TRUE), list(ipc, trm_u, wb, b1s[, .(mes, dap, f103010)]))
M[, `:=`(ano = as.integer(substr(mes, 1, 4)), m = as.integer(substr(mes, 6, 7)))]; M <- M[m %in% c(1:3, 7:9)][, sem := ifelse(m <= 6, "A", "B")]
R <- M[, .(DAP_intl_real = mean(dap_usd * trm / ipc) * ref * 50 / 1000, DAP_SIPSA_real = mean(dap / ipc) * ref, n1030_SIPSA_real = mean(f103010 / ipc) * ref), by = .(ano, sem)]
b2 <- merge(E, R, by = c("ano", "sem"), all.x = TRUE)
setcolorder(b2, c("cod", "dep", "ano", "sem", "area_sembrada", "area_cosechada", "produccion_t", "rend", "DAP_intl_real", "DAP_SIPSA_real", "n1030_SIPSA_real"))
escribir(b2[order(cod, ano, sem)], "b2_panel_eva_frijol.csv")

# municipios productores: los que tienen frijol en la eva 2025, con produccion promedio 2023-2025 y coordenadas
dv <- fread(file.path(RAW, "divipola/divipola_gdxc-w37w.csv"), colClasses = "character", encoding = "UTF-8")
dv <- dv[, .(cod = cod_mpio, lat = as.numeric(sub(",", ".", latitud)), lon = as.numeric(sub(",", ".", longitud)))]
e2[, municipio := e2raw$municipio]; mp <- e2[ano == 2025, .(municipio = municipio[1], depto = dep[1], prod2025 = sum(p)), by = cod]
mp <- merge(mp, e2[ano %in% 2023:2025, .(prod_2325 = np_round(kahan(p) / 3, 1)), by = cod], by = "cod", all.x = TRUE); mp <- merge(mp, dv, by = "cod", all.x = TRUE)
escribir(mp[order(cod), .(cod, municipio, depto, prod2025, prod_2325, lat, lon)], "b3_municipios_productores.csv")


# ------------------------------------------------------------ #
#                 CALENDARIO DE COSECHA (UPRA)                 #
# ------------------------------------------------------------ #

# % de la cosecha anual en cada mes, promedio 2023-2025 por departamento
cal <- fread(file.path(RAW, "eva/calendario_6nv9-uruw_frijol.csv"), encoding = "UTF-8")[calendario == "Cosechas"]; cal[, departamento := toupper(departamento)]
b3c <- cal[, lapply(.SD, function(v) np_round(kahan(v) / length(v), 1)), by = departamento, .SDcols = MMM][order(departamento)]; escribir(b3c, "b3_calendario_cosecha_eva.csv")


# ------------------------------------------------------------ #
#           FLUJOS DE ABASTECIMIENTO (SIPSA-A) Y TIEMPOS       #
# ------------------------------------------------------------ #

CIUDADES <- c("Armenia", "Barranquilla", "Bogotá", "Bucaramanga", "Cali", "Cartagena", "Cúcuta", "Ibagué", "Manizales",
              "Medellín", "Montería", "Neiva", "Pereira", "Popayán", "Santa Marta", "Sincelejo", "Valledupar", "Villavicencio")

# lee las hojas del microdato y deja solo el frijol seco
leer_abastecimiento <- function(f, alimento = "Fríjol") {
  rbindlist(lapply(excel_sheets(f), function(sh) {
    d <- leer_hoja(f, sh); hr <- fila_encabezado(d, "^Fecha", "Cant"); if (is.na(hr) || nrow(d) < 100) return(NULL)
    h <- trimws(unlist(d[hr])); d <- d[-(1:hr)]; g <- function(p) d[[grep(p, h, ignore.case = TRUE)[1]]]
    x <- data.table(mercado = g("Mercado|^Fuente"), fecha = g("^Fecha"), dep = trimws(g("^Departamento")), cod = g("(C.digo|Divipola).*Municipio"), ali = trimws(g("^(Ali|Alimento)$")), kg = g("Cant"))
    x[ali == alimento]
  }))
}

A <- rbindlist(lapply(anios_abas, function(y) leer_abastecimiento(file.path(RAW, sprintf("sipsa_abastecimiento/microdato-abastecimiento-%d.xlsx", y)))))
A[, `:=`(cod = gsub("[^0-9A-Za-z.]", "", cod), kg = num(kg), mes = format(fecha_excel(fecha), "%Y-%m"), ciudad = trimws(sub("\\s*\\(.*$", "", sub(",.*$", "", gsub('"', "", mercado)))))]

# solo origen nacional (las importaciones vienen con depto "OTRO" y codigo de pais) y las 18 ciudades
A <- A[dep != "OTRO" & grepl("^[0-9]{5}$", cod) & !startsWith(cod, "00") & ciudad %in% CIUDADES & mes <= FIN_PRECIOS]

# toneladas por mes, ciudad y municipio (solo flujos positivos; los ceros los agrega el modelo)
b3f <- A[, .(t = round_half_up(sum(kg, na.rm = TRUE) / 1000, 1)), by = .(mes, ciudad, cod)][order(mes, ciudad, cod)]; escribir(b3f, "b3_flujos_municipio_ciudad_mes_2018_2026.csv")

# tiempos de viaje: se copia el archivo de data/ (hecho en marzo de 2025)

# osrm cambia con las ediciones de openstreetmap, asi que una consulta nueva da minutos un poco distintos
file.copy("data/b3_tiempos_osrm.csv", file.path(OUT, "b3_tiempos_osrm.csv"), overwrite = TRUE)

# para rehacerlo correr consultar_osrm() (tarda cerca de una hora y necesita jsonlite)
consultar_osrm <- function() {
  COD_CIUDAD <- c(Armenia = "63001", Barranquilla = "08001", "Bogotá" = "11001", Bucaramanga = "68001", Cali = "76001", Cartagena = "13001", "Cúcuta" = "54001",
   "Ibagué" = "73001", Manizales = "17001", "Medellín" = "05001", "Montería" = "23001", Neiva = "41001", Pereira = "66001", "Popayán" = "19001",
  "Santa Marta" = "47001", Sincelejo = "70001", Valledupar = "20001", Villavicencio = "50001")
  
  dest <- dv[match(COD_CIUDAD, cod)]; orig <- dv[cod %in% unique(c(mp$cod, b3f$cod)) & !is.na(lat)]; res <- list()
  
  for (i in seq_len(nrow(orig))) {
    pts <- paste(c(sprintf("%.6f,%.6f", orig$lon[i], orig$lat[i]), sprintf("%.6f,%.6f", dest$lon, dest$lat)), collapse = ";")
    j <- tryCatch(jsonlite::fromJSON(sprintf("https://router.project-osrm.org/table/v1/driving/%s?sources=0&annotations=duration,distance", pts)), error = function(e) NULL); Sys.sleep(1)
    if (is.null(j)) next
    res[[i]] <- data.table(cod = orig$cod[i], ciudad = names(COD_CIUDAD), min = round(j$durations[1, -1] / 60), km = round(j$distances[1, -1] / 1000), snap_km = round(j$sources$distance[1] / 1000))
  }
  escribir(rbindlist(res), "b3_tiempos_osrm.csv")
}