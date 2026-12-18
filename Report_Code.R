# ----------------------------------------------------------------------------- #
#             Código que genera los resultados para el artículo                 #
#          Carlos Eduardo Gonzalez y Juan Camilo Ordoñez Dueñas                 #
#             c.e.gonzalez@cgiar.org |  j.c.ordonez@cgiar.org                   #
# ----------------------------------------------------------------------------- #


# ------------------------------------------------------------ #
#             PAQUETES, CARPETAS Y FUNCIONES BASE              #
# ------------------------------------------------------------ #

# -- Establecer directorio de trabajo
setwd("C:/Users/JCORDONEZ/Downloads/olga_glenn/replication_package/replication_package")
library(sandwich); library(openxlsx);dir.create("output", showWarnings = FALSE)

# -- Lectura de datos y guardado de tablas en Excel

# Función para cargar datos
read_data <- function(file, ...) read.csv(file.path("data", file), stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE, ...)

# Función para guardar los resutlados en .xlsx
save_out <- function(x, file) {
  y <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  for (v in names(y)) { if (is.factor(y[[v]])) y[[v]] <- as.character(y[[v]]); if (is.character(y[[v]])) y[[v]] <- enc2utf8(y[[v]]) }
  names(y) <- enc2utf8(names(y)); hoja <- substr(sub("\\.xlsx$", "", file), 1, 31);wb <- createWorkbook(); addWorksheet(wb, hoja)
  writeData(wb, hoja, y, headerStyle = createStyle(textDecoration = "bold")); freezePane(wb, hoja, firstRow = TRUE)
  setColWidths(wb, hoja, cols = seq_along(y), widths = "auto"); saveWorkbook(wb, file.path("output", file), overwrite = TRUE)
  invisible(x)
}

# Funciones para generar los asteríscos de signficancia en las tablas de salida
stars <- function(p) ifelse(is.na(p), "", ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", ""))))
pz <- function(est, se, h0 = 0) 2 * pnorm(-abs((est - h0) / se))
leer <- read_data; guardar <- save_out; estrellas <- stars

# Definir los meses de paro, covid y Minga
EV_MONTHS <- list(strike = c("2021-05", "2021-06"), covid = c("2020-04", "2020-05"), minga = c("2019-03", "2019-04"))

# -- Funciones para H1: Estiman los rezagos distribuidos con errores Newey-West (12 rezagos)

# arma las columnas de rezagos de 0 a K
lagmat <- function(v, K) sapply(0:K, function(k) c(rep(NA, k), v[seq_len(length(v) - k)]))

dl_model <- function(y, x, months, K = 12, events = FALSE, hac = 12) {
  # cambios en log del frijol y del fertilizante con sus rezagos
  d <- data.frame(dy = c(NA, diff(log(y))), lagmat(c(NA, diff(log(x))), K)); names(d)[-1] <- paste0("x", 0:K)
  # dummies de paro covid y minga si es el modelo 2
  if (events) for (e in names(EV_MONTHS)) d[[e]] <- as.numeric(months %in% EV_MONTHS[[e]])
  # quita NAs corre la regresion y saca errores newey west
  d <- d[complete.cases(d), ]; m <- lm(dy ~ ., data = d); V <- NeweyWest(m, lag = hac, prewhite = FALSE, adjust = FALSE)
  # coefs de los rezagos y suma acumulada
  ix <- paste0("x", 0:K); b <- coef(m)[ix]; Vb <- V[ix, ix]; cum <- cumsum(b)
  # error de cada suma acumulada
  se_cum <- sapply(seq_along(ix), function(j) { w <- c(rep(1, j), rep(0, length(ix) - j)); sqrt(drop(w %*% Vb %*% w)) })
  # traslado total a 12 meses
  eta <- cum[K + 1]; se <- se_cum[K + 1]
  # coefs por mes y acumulados
  out <- list(beta = b, p_beta = pz(b, sqrt(diag(Vb))), cum = cum, se_cum = se_cum,
              # eta12 y prueba de si es igual a 1
              eta12 = unname(eta), se12 = se, p12 = pz(eta, se), p_eq1 = pz(eta, se, 1),
              # eta a 6 meses
              eta6 = unname(cum[7]), se6 = se_cum[7], p6 = pz(cum[7], se_cum[7]),
              # mes donde va la mitad del efecto, n, r2
              k50 = if (eta > 0) which(cum >= 0.5 * eta)[1] - 1 else NA, n = nrow(d), r2 = summary(m)$r.squared, model = m, V = V)
  # coefs de los eventos
  if (events) out$events <- data.frame(event = names(EV_MONTHS), coef = coef(m)[names(EV_MONTHS)], p = pz(coef(m)[names(EV_MONTHS)], sqrt(diag(V)[names(EV_MONTHS)])))
  out
}

# Encuentra el rezago con mayor correlación
lag_profile <- function(y, x, kmax = 18, min_obs = 24) {
  dy <- c(rep(NA, 12), diff(log(y), lag = 12)); dx <- c(rep(NA, 12), diff(log(x), lag = 12)); n <- length(dy)
  r <- sapply(0:kmax, function(k) { xx <- c(rep(NA, k), dx[seq_len(n - k)]); ok <- complete.cases(dy, xx); if (sum(ok) < min_obs) NA else cor(dy[ok], xx[ok]) })
  list(khat = (0:kmax)[which.max(r)], rmax = max(r, na.rm = TRUE), profile = data.frame(k = 0:kmax, r = r))
}

# Regiones departamentos, ciudades y variedades de cada una
REGIONS <- list(
  "South (Cauca, Nariño, Putumayo, Huila)" = list(dep = c("19", "52", "86", "41"), city = c("Popayán", "Neiva", "Florencia"),
  var = c("Fríjol bolón", "Fríjol calima", "Fríjol nima calima")),
  "Centre" = list(dep = c("11", "25", "15", "73", "50"), city = c("Bogotá", "Tunja", "Ibagué", "Villavicencio"),
  var = c("Fríjol bolón", "Fríjol cargamanto rojo", "Fríjol nima calima")),
  "Antioquia and Coffee Axis" = list(dep = c("05", "17", "66", "63"),
  city = c("Medellín", "Marinilla", "El Carmen de Viboral", "Peñol", "San Vicente", "San Vicente Ferrer", "Sonsón", "Armenia", "Manizales", "Pereira"),
  var = c("Fríjol cargamanto rojo", "Fríjol cargamanto blanco", "Fríjol bolón", "Fríjol nima calima", "Fríjol radical")),
  "Valle del Cauca" = list(dep = "76", city = c("Cali", "Buenaventura", "Cartago", "Palmira", "Tuluá"),
  var = c("Fríjol calima", "Fríjol bolón", "Fríjol cargamanto rojo")),
  "Santanderes" = list(dep = c("68", "54"), city = c("Bucaramanga", "Cúcuta"), var = c("Fríjol radical", "Fríjol Zaragoza")),
  "Caribbean" = list(dep = c("20", "23", "70"), city = c("Barranquilla", "Cartagena", "Montería", "Sincelejo", "Santa Marta", "Valledupar"),
  var = c("Fríjol Zaragoza", "Fríjol cabeza negra importado", "Fríjol cabeza negra nacional", "Fríjol palomito importado")))

# rellena meses sin dato interpolando en log
interp_log <- function(v) { i <- seq_along(v); if (sum(!is.na(v)) < 2) return(v); exp(approx(i[!is.na(v)], log(v[!is.na(v)]), xout = i, rule = 2)$y) }

regional_series <- function(reg, months) {
  # precios de frijol por mercado y nombre de la ciudad
  pm <- read_data("b1_precios_frijol_mercado.csv"); pm$city <- trimws(sub(",.*$| \\(.*$", "", pm$mercado))
  # precios de fertilizante por depto con el mes en formato aaaa-mm
  ins <- read_data("b1_insumos_departamento.csv", colClasses = c(cod_depto = "character")); ins$mes <- sprintf("%d-%02d", ins$anio, ins$mes)
  # promedio de las marcas por mes depto y producto
  ins <- aggregate(precio_bulto_50kg ~ mes + cod_depto + producto, data = ins, FUN = mean)
  # frijol de la region media geometrica de variedades y mercados
  f <- pm[pm$city %in% reg$city & pm$producto %in% reg$var, ]; bean <- exp(tapply(log(f$precio), f$mes, mean))[months]
  # fertilizante de la region promedio de los deptos
  fe <- ins[ins$cod_depto %in% reg$dep, ]; fert <- function(p) { z <- fe[fe$producto == p, ]; tapply(z$precio_bulto_50kg, z$mes, mean)[months] }
  # serie mensual de la region con cobertura frijol dap y 10-30-10
  data.frame(mes = months, coverage = mean(!is.na(bean)), bean = interp_log(as.numeric(bean)),
  dap = interp_log(as.numeric(fert("DAP"))), npk = interp_log(as.numeric(fert("10-30-10"))))
}

# -- H2 mco con efectos fijos y errores por municipio y semestre
# resta el promedio de cada grupo (quita el efecto fijo)
demean <- function(M, g) M - apply(as.matrix(M), 2, function(v) ave(v, g))
# parte del medio del sandwich para errores agrupados
cl_meat <- function(X, e, g) { s <- rowsum(X * e, g); crossprod(s) }

fe_ols <- function(d, y, x, fe = "cod", cl = c("cod", "per"), k_extra = 0) {
  # quita NAs y variables que no cambian
  d <- d[complete.cases(d[, c(y, x)]), ]; x <- x[vapply(x, function(v) length(unique(d[[v]])) > 1, logical(1))]
  # quita el efecto fijo del municipio a y y a las x
  Y <- demean(d[[y]], d[[fe]]); X <- demean(as.matrix(d[, x]), d[[fe]])
  # coefs por mco y residuos
  XtX <- crossprod(X); b <- solve(XtX, crossprod(X, Y)); e <- drop(Y - X %*% b)
  # n, k y numero de grupos de cada cluster
  N <- nrow(d); K <- length(x) + k_extra; B <- solve(XtX); G <- sapply(cl, function(v) length(unique(d[[v]]))); Gm <- min(G)
  # varianza agrupada con la correccion de muestra pequeña de fixest
  vc <- function(g) Gm / (Gm - 1) * (N - 1) / (N - K) * (B %*% cl_meat(X, e, g) %*% B)
  # a dos vias es municipio + semestre - el cruce
  V <- if (length(cl) == 1) vc(d[[cl]]) else vc(d[[cl[1]]]) + vc(d[[cl[2]]]) - vc(paste(d[[cl[1]]], d[[cl[2]]]))
  # nombres a coefs y varianza
  dimnames(V) <- list(x, x); b <- drop(b); names(b) <- x
  # coefs, errores, n, municipios, semestres y r2 within
  list(b = b, V = V, se = suppressWarnings(sqrt(diag(V))), n = N, munis = length(unique(d$cod)),
       periods = length(unique(d$per)), r2w = 1 - sum(e^2) / sum(Y^2), G = G)
}


# valor p con t y suma de coefs con su error (para eta en H2)
p_t <- function(est, se, df) 2 * pt(-abs(est / se), df)
lincom <- function(m, w) { w <- w[names(m$b)]; w[is.na(w)] <- 0; est <- sum(w * m$b); se <- sqrt(drop(t(w) %*% m$V %*% w)); c(est = est, se = se) }

# H3 cuanto cambia el flujo si el precio sube 10% segun la cosecha
efecto_precio <- function(est, s = c(0, 0.25, 0.5), p = "rel_l1", px = "rel_x_cosP") {
  b <- est$tabla$coef; names(b) <- est$tabla$variable; V <- est$V
  do.call(rbind, lapply(s, function(si) {
    e <- b[p] + si * b[px]; se <- sqrt(V[p, p] + si^2 * V[px, px] + 2 * si * V[p, px])
    data.frame(cosecha = si, cambio_10pct = 100 * (1.1^e - 1), lo = 100 * (1.1^(e - 1.96 * se) - 1), hi = 100 * (1.1^(e + 1.96 * se) - 1))
  }))
}


# ------------------------------------------------------------ #
#           ESTADÍSTICAS DESCRIPTIVAS: TABLAS 2, 4 Y 6         #
# ------------------------------------------------------------ #

# -- Extraer series 
s <- read_data("b1_series_nacionales.csv");s <- s[s$mes <= "2026-09", ]                         
ipc_ref <- s$ipc[s$mes == "2026-09"];s$ratio <- s$dap / s$frijol4 # kilos de frijol para comprar un bulto de DAP

# Panel  de H2 
p <- read_data("b2_panel_eva_frijol.csv", colClasses = c(cod = "character"))
p$per <- paste0(p$ano, p$sem)
p <- p[p$ano >= 2018 & !is.na(p$rend) & p$rend >= 0.1 & p$rend <= 6 & p$area_sembrada > 0, ]
p <- p[ave(p$rend, p$cod, FUN = length) >= 8, ]
p <- p[p$ano >= 2019, ]                              # 2019A-2025B; 2018 no tiene precio rezagado

# -------------- RESUMEN DESCRIPTIVO, TABLA 2 --------------------- #
# Función para extrarer las descriptivas
dstat <- function(v) { v <- v[!is.na(v)];c(mean = mean(v), sd = sd(v), cv_pct = 100 * sd(v) / mean(v), min = min(v), max = max(v), n = length(v)) }

# tabla per se
table2 <- rbind("DAP, national (COP per 50-kg bag)"= dstat(s$dap),"10-30-10, national (COP per 50-kg bag)"  = dstat(s$f103010),"Bean, national, 4 varieties (COP per kg)"= dstat(s$frijol4),
"Bolón bean, Popayán (COP per kg)" = dstat(s$bolon_popayan),"DAP-to-bean price ratio (kg of beans per bag)" = dstat(s$ratio),"Planted area per municipality (ha)"  = dstat(p$area_sembrada),
"Harvested area per municipality (ha)"= dstat(p$area_cosechada),"Production per municipality (t)" = dstat(p$produccion_t),"Yield (t/ha)" = dstat(p$rend))
table2 <- data.frame(variable = rownames(table2), table2, row.names = NULL)
save_out(table2, "table2_descriptives.xlsx")

# -------------- RESUMEN DESCRIPTIVO, TABLA 4 --------------------- #

per4 <- cut(as.integer(substr(s$mes, 1, 4)), c(2017, 2020, 2023, 2026), labels = c("2018-2020", "2021-2023", "2024-Sep 2026"))
r <- function(v) v / s$ipc * ipc_ref
table4 <- aggregate(data.frame(DAP_nominal = s$dap, DAP_real = r(s$dap), NPK_nominal = s$f103010, NPK_real = r(s$f103010),bean_nominal = s$frijol4, bean_real = r(s$frijol4), bolon_popayan_nominal = s$bolon_popayan,DAP_to_bean_ratio_kg = s$ratio), by = list(period = per4), FUN = mean, na.rm = TRUE)
save_out(table4, "table4_prices_by_period.xlsx")

# -------------- RESUMEN DESCRIPTIVO, TABLA 6 --------------------- #

sem <- aggregate(cbind(planted = p$area_sembrada, harvested = p$area_cosechada, production = p$produccion_t),by = list(per = p$per), FUN = sum)
# municipios por semestre y precios hasta dic-2025 (ultimo semestre de la EVA)
sem$municipalities <- as.vector(tapply(p$cod, p$per, function(x) length(unique(x)))[sem$per]);s2 <- s[s$mes <= "2025-12", ]
s2$per <- paste0(substr(s2$mes, 1, 4), ifelse(as.integer(substr(s2$mes, 6, 7)) <= 6, "A", "B"))
# precio real promedio del DAP y 10-30-10 en cada semestre
pr <- aggregate(cbind(DAP_real = s2$dap / s2$ipc * ipc_ref, NPK_real = s2$f103010 / s2$ipc * ipc_ref), by = list(per = s2$per), FUN = mean)
sem <- merge(sem, pr, by = "per")

# agrupa los semestres en 3 periodos y promedia
sem$period <- cut(as.integer(substr(sem$per, 1, 4)), c(2018, 2020, 2023, 2025), labels = c("2019-2020", "2021-2023", "2024-2025"))
table6 <- aggregate(sem[, c("planted", "harvested", "production", "municipalities", "DAP_real", "NPK_real")],by = list(period = sem$period), FUN = mean)
# rendimiento del periodo = produccion / area cosechada
table6$yield <- table6$production / table6$harvested
save_out(table6, "table6_panel_by_period.xlsx"); save_out(sem, "table6_panel_by_semester.xlsx")

# ------------------------------------------------------------ #
#      H1: TRANSMISIÓN DEL PRECIO DEL FERTILIZANTE AL FRIJOL   #
# ------------------------------------------------------------ #

# -- Definir series
s <- read_data("b1_series_nacionales.csv");s <- s[s$mes <= "2026-09", ]                  

# último mes con precio de fertilizante
mo <- s$mes;real <- function(v) v / s$ipc 

# deflactado con el IPC total
FERT <- c(DAP = "dap", `10-30-10` = "f103010")

# Series nacionales, reales y nominales
nat <- list()
for (fl in names(FERT)) for (ev in c(FALSE, TRUE)) {nat[[paste(fl, ev)]] <- dl_model(real(s$frijol4), real(s[[FERT[fl]]]), mo, events = ev)}
nat_nom <- lapply(FERT, function(f) dl_model(s$frijol4, s[[f]], mo))
khat_real <- lapply(FERT, function(f) lag_profile(real(s$frijol4), real(s[[f]])))
khat_nom  <- lapply(FERT, function(f) lag_profile(s$frijol4, s[[f]]))

# Series regionales (nominales) y tabla 3
reg <- lapply(REGIONS, regional_series, months = mo)
row3 <- function(label, m, k) c(label = label, eta = unname(m$eta12), se = unname(m$se12), p = unname(m$p12), p_eq1 = unname(m$p_eq1), lag = if (m$p12 < 0.10) k$khat else NA)
t3 <- list()

# --------------  TABLA 3 --------------------- #

for (fl in names(FERT)) {
  f <- FERT[fl]
  # primero las dos filas nacionales nominal y real
  rows <- list(row3("National, nominal prices (4 varieties)", nat_nom[[fl]], khat_nom[[fl]]),
               row3("National, real prices (4 varieties)", nat[[paste(fl, FALSE)]], khat_real[[fl]]))
  for (r in names(reg)) {
    d <- reg[[r]]; x <- if (f == "dap") d$dap else d$npk
    # si la region no tiene precio de ese fertilizante queda en NA
    if (all(is.na(x))) { rows[[length(rows) + 1]] <- c(label = r, eta = NA, se = NA, p = NA, p_eq1 = NA, lag = NA); next }
    # modelo de rezagos y rezago de max correlacion para la region
    rows[[length(rows) + 1]] <- row3(r, dl_model(d$bean, x, mo), lag_profile(d$bean, x))
  }
  # junta todo en una tabla y pone el nombre del fertilizante en las columnas
  z <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  z[, -1] <- lapply(z[, -1], as.numeric); names(z)[-1] <- paste0(names(z)[-1], "_", fl); t3[[fl]] <- z
}

# Organizar y guardarla
table3 <- merge(t3[[1]], t3[[2]], by = "label", sort = FALSE)
save_out(table3, "table3_pass_through_by_region.xlsx")

# --------------  TABLA 5 --------------------- #
t5 <- list()
for (fl in names(FERT)) {
  f <- FERT[fl]
  # serie nacional en real y las 4 primeras regiones en nominal
  series <- c(list("National (real)" = list(y = real(s$frijol4), x = real(s[[f]]))),
              lapply(reg[1:4], function(d) list(y = d$bean, x = if (f == "dap") d$dap else d$npk)))
  for (nm in names(series)) {
    # modelo 1 sin eventos y modelo 2 con paro covid y minga
    m1 <- dl_model(series[[nm]]$y, series[[nm]]$x, mo, events = FALSE)
    m2 <- dl_model(series[[nm]]$y, series[[nm]]$x, mo, events = TRUE)
    # una fila por mercado con eta6 eta12 y k50 de los dos modelos
    t5[[length(t5) + 1]] <- data.frame(market = nm, row.names = NULL, fertiliser = fl,
    M1_eta6 = m1$eta6, M1_p6 = m1$p6, M1_eta12 = m1$eta12, M1_p12 = m1$p12, M1_p_eq1 = m1$p_eq1, M1_k50 = m1$k50,
    M2_eta6 = m2$eta6, M2_p6 = m2$p6, M2_eta12 = m2$eta12, M2_p12 = m2$p12, M2_p_eq1 = m2$p_eq1, M2_k50 = m2$k50)
  }
}

# guardarla
table5 <- do.call(rbind, t5)
save_out(table5, "table5_speed_of_adjustment.xlsx")


# --------------  TABLA OPCIONAL(Sólo se extare como informacion) --------------------- #

# fig: correlacion por rezago, nacional y por region
prof <- rbind(do.call(rbind, lapply(names(FERT), function(fl) cbind(series = "National (real)", fertiliser = fl, khat_real[[fl]]$profile))),
              do.call(rbind, lapply(names(reg), function(r) do.call(rbind, lapply(names(FERT), function(fl) {
                x <- if (fl == "DAP") reg[[r]]$dap else reg[[r]]$npk
                # se salta la region si no tiene precio de ese fertilizante
                if (all(is.na(x))) return(NULL)
                cbind(series = r, fertiliser = fl, lag_profile(reg[[r]]$bean, x)$profile) })))))
save_out(prof, "figS1_lag_correlation_profile.xlsx")

# nota: traslado al IPC de leguminosas secas, muestra feb-2019 a sep-2026
noteS1 <- do.call(rbind, lapply(c(list(`Wholesale bean (4 varieties)` = "frijol4"), as.list(FERT)), function(f) {
  m <- dl_model(real(s$ipc_legumbres), real(s[[f]]), mo)
  data.frame(eta = m$eta12, se = m$se12, ci_low = m$eta12 - 1.96 * m$se12, ci_high = m$eta12 + 1.96 * m$se12,
             p = m$p12, n = m$n, first_month = mo[as.integer(rownames(m$model$model))[1]])
}))

noteS1 <- cbind(relation = paste("Dry legumes CPI <-", rownames(noteS1)), noteS1)
# save_out(noteS1, "noteS1_cpi_dry_legumes.xlsx")


# --------------  TABLA SUPLEMENTARIA 2 --------------------- #

# transmision asimetrica, alzas y bajas del fertilizante por separado
asym <- function(y, x, K = 12) {
  dx <- c(NA, diff(log(x)))
  # subidas y bajadas con sus 12 rezagos
  d <- data.frame(dy = c(NA, diff(log(y))), lagmat(pmax(dx, 0), K), lagmat(pmin(dx, 0), K))
  names(d)[-1] <- c(paste0("u", 0:K), paste0("d", 0:K)); d <- d[complete.cases(d), ]
  m <- lm(dy ~ ., data = d); V <- NeweyWest(m, lag = 12, prewhite = FALSE, adjust = FALSE); b <- coef(m)
  lc <- function(w) { est <- sum(w * b); se <- sqrt(drop(t(w) %*% V %*% w)); c(est, se, pz(est, se)) }
  wu <- setNames(as.numeric(grepl("^u", names(b))), names(b)); wd <- setNames(as.numeric(grepl("^d", names(b))), names(b))
  # traslado de alzas, de bajas y la diferencia
  r <- rbind(lc(wu), lc(wd), lc(wu - wd)); colnames(r) <- c("estimate", "se", "p")
  data.frame(component = c("Increases", "Decreases", "Difference"), r,
             months_up = sum(dx > 0, na.rm = TRUE), months_down = sum(dx < 0, na.rm = TRUE), n = nrow(d))
}
tS2 <- do.call(rbind, lapply(names(FERT), function(fl) rbind(
  cbind(fertiliser = fl, prices = "real",    asym(real(s$frijol4), real(s[[FERT[fl]]]))),
  cbind(fertiliser = fl, prices = "nominal", asym(s$frijol4, s[[FERT[fl]]])))))
save_out(tS2, "tableS2_asymmetric_pass_through.xlsx")

# --------------  TABLA SUPLEMENTARIA 3 --------------------- #

# transmision nacional en real, modelo 1 y 2 por fertilizante
tS3 <- do.call(rbind, lapply(names(FERT), function(fl) do.call(rbind, lapply(c(FALSE, TRUE), function(ev) {
  
  # toma el modelo nacional ya estimado (sin o con eventos)
  m <- nat[[paste(fl, ev)]]
  
  # beta del rezago 3, eta6, eta12, k50, r2 y n
  out <- data.frame(fertiliser = fl, model = ifelse(ev, "Model 2", "Model 1"),beta3 = m$beta[4], p_beta3 = m$p_beta[4], eta6 = m$eta6, p_eta6 = m$p6,
  eta12 = m$eta12, se_eta12 = m$se12, p_eta12 = m$p12, p_eq1 = m$p_eq1, k50 = m$k50,r2 = m$r2, n = m$n)
  
  # coef y p de cada evento, solo en el modelo 2 (en el 1 queda NA)
  for (e in names(EV_MONTHS)) {
    out[[paste0(e, "_coef")]] <- if (ev) m$events$coef[m$events$event == e] else NA
    out[[paste0(e, "_p")]]    <- if (ev) m$events$p[m$events$event == e] else NA }
  out}))))

# muestra la tabla y la guarda
save_out(tS3, "tableS3_national_pass_through.xlsx")


# ------------------------------------------------------------ #
#        H2: RESPUESTA DEL ÁREA SEMBRADA Y DEL RENDIMIENTO     #
# ------------------------------------------------------------ #

# precios reales del fertilizante por semestre (pesos de sep-2026)
s_all <- read_data("b1_series_nacionales.csv")
ipc_ref <- s_all$ipc[s_all$mes == "2026-09"]
s <- s_all[s_all$mes <= "2025-12", ]
# semestre A ene-jun y B jul-dic
s$per <- paste0(substr(s$mes, 1, 4), ifelse(as.integer(substr(s$mes, 6, 7)) <= 6, "A", "B"))
PR <- aggregate(cbind(DAPr = s$dap / s$ipc * ipc_ref, NPKr = s$f103010 / s$ipc * ipc_ref), by = list(per = s$per), FUN = mean)
# lista de semestres y el semestre anterior de cada uno
pers <- PR$per; prev <- setNames(c(NA, head(pers, -1)), pers)

# lo mismo por departamento, para las regiones
ins <- read_data("b1_insumos_departamento.csv", colClasses = c(cod_depto = "character"))
ins$mes <- sprintf("%d-%02d", ins$anio, ins$mes)
ins <- merge(ins, s_all[, c("mes", "ipc")], by = "mes")
ins$real <- ins$precio_bulto_50kg / ins$ipc * ipc_ref
ins$per <- paste0(ins$anio, ifelse(as.integer(substr(ins$mes, 6, 7)) <= 6, "A", "B"))


# panel municipal de la EVA (desde 2018, rendimientos razonables, 8 semestres o mas)
p0 <- read_data("b2_panel_eva_frijol.csv", colClasses = c(cod = "character")); p0$per <- paste0(p0$ano, p0$sem)
p <- p0[p0$ano >= 2018 & !is.na(p0$rend) & p0$rend >= 0.1 & p0$rend <= 6 & p0$area_sembrada > 0, ]; p <- p[ave(p$rend, p$cod, FUN = length) >= 8, ]
# controles: tendencia, semestre B, el niño y eventos
p$tend <- match(p$per, pers); p$B <- as.numeric(p$sem == "B"); p$nino <- as.numeric(p$ano %in% c(2023, 2024))
p$strike <- as.numeric(p$per == "2021A"); p$covid <- as.numeric(p$per == "2020A"); p$minga <- as.numeric(p$per == "2019A")
p$la <- log(p$area_sembrada); p$lr <- log(p$rend); p$dep2 <- substr(p$cod, 1, 2)
# precio nacional del semestre y del anterior
for (f in c("DAP", "NPK")) { v <- setNames(PR[[paste0(f, "r")]], PR$per); p[[paste0("l", f, "0")]] <- log(v[p$per]); p[[paste0("l", f, "1")]] <- log(v[prev[p$per]]) }
# region de cada municipio y su precio regional
REG2 <- lapply(REGIONS[1:4], `[[`, "dep"); p$region <- "Other"; for (r in names(REG2)) p$region[p$dep2 %in% REG2[[r]]] <- r
for (r in names(REG2)) for (f in c("DAP", "NPK")) {
  z <- ins[ins$cod_depto %in% REG2[[r]] & ins$producto == ifelse(f == "DAP", "DAP", "10-30-10"), ]; rp <- tapply(z$real, z$per, mean); m <- p$region == r
  p[m, paste0("r", f, "0")] <- log(rp[p$per[m]]); p[m, paste0("r", f, "1")] <- log(rp[prev[p$per[m]]])
}
C1 <- c("tend", "B"); C2 <- c(C1, "nino", "strike", "covid", "minga"); panel_h2 <- p   # copia para las pruebas del bloque 6

# estima un modelo y saca efecto actual, rezagado, eta y controles
fit <- function(d, y, f, ctrl, pre = "l") {
  # pre = "l" precio nacional, pre = "r" precio regional
  x <- paste0(pre, f, 0:1); d <- d[complete.cases(d[, c(x, y)]), ]
  
  # errores por municipio y semestre, eta = efecto actual + rezagado
  m <- fe_ols(d, y, c(x, ctrl), cl = c("cod", "per")); df <- min(m$G) - 1; e <- lincom(m, setNames(c(1, 1), x))
  out <- data.frame(g0 = m$b[x[1]], se0 = m$se[x[1]], p0 = p_t(m$b[x[1]], m$se[x[1]], df),g1 = m$b[x[2]], se1 = m$se[x[2]], p1 = p_t(m$b[x[2]], m$se[x[2]], df),
  eta = e[["est"]], se_eta = e[["se"]], p_eta = pz(e[["est"]], e[["se"]]),n = m$n, munis = m$munis, semesters = m$periods, r2_within = m$r2w, row.names = NULL)
  
  # si la varianza a dos vias de un control no sale se usa la de municipio (marca †)
  m1 <- fe_ols(d, y, c(x, ctrl), cl = "cod")
  for (c in setdiff(names(m$b), x)) {
    two <- is.finite(m$se[c]) && m$se[c] > 1e-10; out[[paste0(c, "_coef")]] <- m$b[c]
    out[[paste0(c, "_p")]] <- if (two) p_t(m$b[c], m$se[c], df) else p_t(m1$b[c], m1$se[c], length(unique(d$cod)) - 1); out[[paste0(c, "_dagger")]] <- !two
  }
  out
}
# area y rendimiento, DAP y 10-30-10, modelo 1 y 2, nacional y por region
res <- list()
for (y in c("la", "lr")) for (f in c("DAP", "NPK")) for (k in c("M1", "M2")) {
  ctrl <- if (k == "M1") C1 else C2; oc <- ifelse(y == "la", "Planted area", "Yield"); fz <- ifelse(f == "DAP", "DAP", "10-30-10")
  res[[length(res) + 1]] <- cbind(region = "National", outcome = oc, fertiliser = fz, model = k, fit(p, y, f, ctrl))
  for (r in names(REG2)) res[[length(res) + 1]] <- cbind(region = r, outcome = oc, fertiliser = fz, model = k, fit(p[p$region == r, ], y, f, ctrl, pre = "r"))
}
bind <- function(L) { nm <- unique(unlist(lapply(L, names))); do.call(rbind, lapply(L, function(z) { z[setdiff(nm, names(z))] <- NA; z[nm] })) }
H2 <- bind(res)


# diferencia entre la elasticidad del area y la del rendimiento (ec. 4d)
diff_test <- function(f, ctrl) {
  x <- paste0("l", f, 0:1); regs <- c(x, ctrl)
  # apila area y rendimiento en una sola regresion con interacciones
  st <- rbind(transform(p, y = la, o = "a"), transform(p, y = lr, o = "y")); st <- st[complete.cases(st[, regs]), ]
  st$oy <- as.numeric(st$o == "y"); for (v in regs) st[[paste0(v, "_y")]] <- st[[v]] * st$oy
  
  # efecto fijo municipio x variable, cluster por municipio
  st$cl_mun <- st$cod; st$cod <- paste(st$cod, st$o)
  m <- fe_ols(st, "y", c(regs, paste0(regs, "_y")), cl = c("cl_mun", "per"))
  e <- lincom(m, setNames(c(-1, -1), paste0(x, "_y"))); data.frame(fertiliser = f, est = e[["est"]], se = e[["se"]], p = pz(e[["est"]], e[["se"]]))
}

DIFF <- do.call(rbind, lapply(c("DAP", "NPK"), function(f) rbind(cbind(model = "M1", diff_test(f, C1)), cbind(model = "M2", diff_test(f, C2)))))

# --------------  TABLA SUPLMENTARIA 4 y TABLA 7 --------------------- #

tS4 <- H2[H2$region == "National", ]; cat("\n--- Table S4 ---\n"); print(tS4[, 1:16], digits = 3); print(DIFF, digits = 3)
save_out(tS4, "tableS4_national_panel.xlsx"); save_out(DIFF, "tableS4_area_minus_yield.xlsx")
table7 <- H2[, c("region", "outcome", "fertiliser", "model", "eta", "se_eta", "p_eta", "munis")]; cat("\n--- Table 7 ---\n"); print(table7, digits = 3)
save_out(table7, "table7_regional_area_yield.xlsx")

# --------------  TABLA 8 --------------------- #

# tabla 8: el mismo modelo en diferencias, gap 1 = semestre a semestre, gap 2 = año a año
p$ti <- setNames(seq_along(pers), pers)[p$per]; tab8 <- list()
for (gap in 1:2) {
  # cruza cada municipio con su dato de hace gap semestres y saca la diferencia de area y rendimiento
  q <- merge(p, transform(p[, c("cod", "ti", "la", "lr")], ti = ti + gap), by = c("cod", "ti"), suffixes = c("", "_p")); q$dla <- q$la - q$la_p; q$dlr <- q$lr - q$lr_p
  for (f in c("DAP", "NPK")) {
    # cambio del precio en el mismo gap y su rezago
    lp <- log(setNames(PR[[paste0(f, "r")]], PR$per)); d0 <- lp - c(rep(NA, gap), head(lp, -gap)); d1 <- c(NA, head(d0, -1)); names(d1) <- names(d0)
    q$d0 <- d0[q$per]; q$d1 <- d1[q$per]
    for (yv in c("dla", "dlr")) for (k in c("M1", "M2")) {
      # semestre B solo en gap 1 (en gap 2 se compara el mismo semestre)
      ctrl <- c(if (gap == 1) "B", if (k == "M2") c("nino", "strike", "covid", "minga")); dd <- q[complete.cases(q[, c("d0", "d1", yv)]), ]
      # mco con constante: un solo grupo para que el demeaning quite el intercepto
      m <- fe_ols(transform(dd, g = 1), yv, c("d0", "d1", ctrl), fe = "g", cl = c("cod", "per"), k_extra = 1); e <- lincom(m, c(d0 = 1, d1 = 1))
      tab8[[length(tab8) + 1]] <- data.frame(spec = ifelse(gap == 1, "Semester differences", "Year-on-year differences"), fertiliser = ifelse(f == "DAP", "DAP", "10-30-10"),
      outcome = ifelse(yv == "dla", "Planted area", "Yield"), model = k, eta = e[["est"]], se = e[["se"]], p = pz(e[["est"]], e[["se"]]), n = m$n)
    }
  }
}
# se pega el resultado en niveles (tabla S4) para comparar
table8 <- rbind(do.call(rbind, tab8), data.frame(spec = "Levels + FE (baseline)", fertiliser = tS4$fertiliser, outcome = tS4$outcome, model = tS4$model,eta = tS4$eta, se = tS4$se_eta, p = tS4$p_eta, n = tS4$n))
save_out(table8, "table8_levels_vs_differences.xlsx")

# referencia de largo plazo 2006-2025 con el precio internacional del DAP
q <- p0[!is.na(p0$rend) & p0$rend >= 0.1 & p0$rend <= 6 & p0$area_sembrada > 0, ]; q <- q[ave(q$rend, q$cod, FUN = length) >= 8, ]
# controles: tendencia, semestre B, años el niño y cambio de metodologia de la EVA en 2019
q$tend <- match(q$per, sort(unique(q$per))); q$B <- as.numeric(q$sem == "B"); q$nino <- as.numeric(q$ano %in% c(2009, 2010, 2015, 2016, 2023, 2024)); q$d2019 <- as.numeric(q$ano >= 2019)
q <- q[!is.na(q$DAP_intl_real), ]; q$lp <- log(q$DAP_intl_real); q$la <- log(q$area_sembrada); q$lr <- log(q$rend)   # 2006B-2025B
# elasticidad del area y del rendimiento al precio del DAP con su IC
longrun <- do.call(rbind, lapply(c("la", "lr"), function(y) {
  m <- fe_ols(q, y, c("lp", "tend", "B", "nino", "d2019"), cl = c("cod", "per")); b <- m$b[["lp"]]; se <- m$se[["lp"]]
  data.frame(outcome = ifelse(y == "la", "Planted area", "Yield"), elasticity = b, se = se, ci_low = b - 1.96 * se, ci_high = b + 1.96 * se,
  p = p_t(b, se, min(m$G) - 1), n = m$n, munis = m$munis, semesters = m$periods)
}))
save_out(longrun, "H2_long_run_reference_2006_2025.xlsx")
 

# ------------------------------------------------------------ #
#         H3: MODELO GRAVITACIONAL DE DESTINOS DEL FRIJOL      #
# ------------------------------------------------------------ #


# -- ppml con efectos fijos absorbidos y errores agrupados -- #
ppml_fe <- function(datos, x, fe, cluster = "cod", tol = 1e-10, maxit = 100) {
  # quita grupos de efectos fijos que suman cero (no aportan y el ppml no converge con ellos)
  keep <- rep(TRUE, nrow(datos))
  repeat { k2 <- keep; for (f in fe) { s <- ave(datos$t[k2], datos[[f]][k2], FUN = sum); k2[k2] <- s > 0 }; if (identical(k2, keep)) break; keep <- k2 }
  D <- datos[keep, ]; y <- D$t; X <- as.matrix(D[, x, drop = FALSE]); gs <- lapply(fe, function(f) as.integer(factor(D[[f]])))
  # quita los efectos fijos restando promedios ponderados hasta que no cambie
  demean <- function(M, w) {
    M <- as.matrix(M); sw <- lapply(gs, function(g) drop(rowsum(w, g)))
    for (it in 1:10000) { M0 <- M; for (j in seq_along(gs)) M <- M - (rowsum(M * w, gs[[j]]) / sw[[j]])[gs[[j]], , drop = FALSE]; if (max(abs(M - M0)) < 1e-13 * (1 + max(abs(M)))) break }
    M
  }
  # repite mco ponderado hasta que la devianza se estabiliza
  mu <- (y + mean(y)) / 2; eta <- log(mu); dev0 <- Inf; conv <- FALSE
  for (it in 1:maxit) {
    z <- eta + (y - mu) / mu; ZX <- demean(cbind(z, X), mu); zt <- ZX[, 1]; Xt <- ZX[, -1, drop = FALSE]
    b <- solve(crossprod(Xt * mu, Xt), crossprod(Xt * mu, zt)); eta <- drop(z - (zt - Xt %*% b)); mu <- exp(eta)
    dev <- 2 * sum(ifelse(y > 0, y * log(y / mu), 0) - (y - mu)); if (abs(dev - dev0) / (0.1 + abs(dev)) < tol) { conv <- TRUE; break }; dev0 <- dev
  }
  b <- drop(b); names(b) <- x; bread <- solve(crossprod(Xt * mu, Xt)); sc <- Xt * (y - mu)
  meat <- function(g) { G <- length(unique(g)); G / (G - 1) * crossprod(rowsum(sc, g)) }
  # errores agrupados en una o mas dimensiones (suma y resta de los cruces)
  M <- 0; for (k in seq_along(cluster)) for (cb in combn(cluster, k, simplify = FALSE)) M <- M + (-1)^(k + 1) * meat(do.call(paste, D[cb]))
  V <- bread %*% M %*% bread
  # con varias dimensiones se corrige si la varianza sale negativa
  if (length(cluster) > 1) { e <- eigen((V + t(V)) / 2, symmetric = TRUE); V <- e$vectors %*% diag(pmax(e$values, 0), length(b)) %*% t(e$vectors) }
  dimnames(V) <- list(x, x); se <- sqrt(diag(V))
  list(tabla = data.frame(variable = x, coef = b, ee = se, p = 2 * pnorm(-abs(b / se)), row.names = NULL),
       b = b, V = V, mu = mu, keep = keep, n = nrow(D), quitadas = sum(!keep), converged = conv, pseudo_r2 = cor(y, mu)^2)
}


mes_mas <- function(m, k) {a <- as.integer(substr(m, 1, 4)); x <- as.integer(substr(m, 6, 7)) - 1 + k
  sprintf("%04d-%02d", a + x %/% 12, x %% 12 + 1)}

th2 <- function(est, v = "rel_x_cosP") est$tabla[est$tabla$variable == v, c("coef", "ee", "p")]

# Datos y panel municipio × ciudad × mes
fl   <- leer("b3_flujos_municipio_ciudad_mes_2018_2026.csv", colClasses = c(cod = "character"))
mat  <- leer("b3_tiempos_osrm.csv", colClasses = c(cod = "character"))
prod <- leer("b3_municipios_productores.csv", colClasses = c(cod = "character"))
cal  <- leer("b3_calendario_cosecha_eva.csv")
pm   <- leer("b1_precios_frijol_mercado.csv")
mat  <- mat[!mat$cod %in% c("91001", "52390") & !is.na(mat$min), ]
prod <- prod[, c("cod", "depto")]          # todos los productores; la muestra se filtra abajo por ventas

# Definir departamentos y municipios
ciudad_depto <- c(Armenia = "Quindío", Barranquilla = "Atlántico", "Bogotá" = "Cundinamarca",
Bucaramanga = "Santander", Cali = "Valle del Cauca", Cartagena = "Bolívar",
"Cúcuta" = "Norte de Santander", "Ibagué" = "Tolima", Manizales = "Caldas",
"Medellín" = "Antioquia", "Montería" = "Córdoba", Neiva = "Huila", Pereira = "Risaralda",
"Popayán" = "Cauca", "Santa Marta" = "Magdalena", Sincelejo = "Sucre",
Valledupar = "Cesar", Villavicencio = "Meta")

# precio relativo de cada ciudad: log precio menos el promedio de las ciudades, por variedad y mes (sin importados)
pm <- pm[!grepl("importado", pm$producto), ]; pm$ciudad <- trimws(sub(",.*$", "", pm$mercado))
pm$ciudad[startsWith(pm$ciudad, "Bogotá")] <- "Bogotá"; pm$ciudad[startsWith(pm$ciudad, "Santa Marta")] <- "Santa Marta"
pm$lp <- log(pm$precio); pm$rel <- pm$lp - ave(pm$lp, pm$producto, pm$mes, FUN = mean); pc <- aggregate(rel ~ ciudad + mes, data = pm, FUN = mean)
# rezagos 0 a 3 meses por mes calendario (si falta un mes queda NA)
precios <- Reduce(function(a, k) { l <- pc; l$mes <- mes_mas(l$mes, k); names(l)[3] <- paste0("rel_l", k); merge(a, l, by = c("ciudad", "mes"), all = TRUE) },
1:3, init = setNames(pc, c("ciudad", "mes", "rel_l0")))

# panel municipio x ciudad x mes, los meses sin envio quedan en 0
d <- merge(merge(mat, prod, by = "cod"), data.frame(mes = sort(unique(fl$mes))), by = NULL); d <- merge(d, fl, by = c("cod", "ciudad", "mes"), all.x = TRUE); d$t[is.na(d$t)] <- 0
# horas de viaje (minimo media hora) y si es el mismo depto
d$ln_horas <- log(pmax(d$min, 30) / 60); d$mismo <- as.integer(d$depto == ciudad_depto[d$ciudad]); d$mm <- as.integer(substr(d$mes, 6, 7)); d$anio <- substr(d$mes, 1, 4)
# cosecha del mes y del mes anterior segun el calendario EVA del depto
calm <- as.matrix(cal[, c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")]); rownames(calm) <- cal$departamento; D <- toupper(d$depto)
d$cosP <- calm[cbind(match(D, rownames(calm)), d$mm)] / 100; d$cosP_l1 <- calm[cbind(match(D, rownames(calm)), (d$mm - 2) %% 12 + 1)] / 100
# putumayo: toda la cosecha en enero (entrevistas)
pu <- d$depto == "Putumayo"; d$cosP[pu] <- as.numeric(d$mm[pu] == 1); d$cosP_l1[pu] <- as.numeric(d$mm[pu] == 2)
# precio x cosecha, tambien con rezagos 0, 2 y 3 para la robustez
d <- merge(d, precios, by = c("ciudad", "mes"), all.x = TRUE); d$rel_x_cosP <- d$rel_l1 * d$cosP
for (k in c(0, 2, 3)) d[[paste0("rel_x_cosP_l", k)]] <- d[[paste0("rel_l", k)]] * d$cosP
# ruta y ciudad x mes del año para los efectos fijos; periodo 2019-01 a 2026-10
d$par <- paste(d$cod, d$ciudad); d$ciudad_mm <- paste(d$ciudad, d$mm); d <- d[!is.na(d$cosP) & !is.na(d$rel_l1) & d$mes >= "2019-01" & d$mes <= "2026-10", ]

# rutas previas: R = ln(1 + toneladas de la ruta en 2018), R01 = si hubo envio en 2018 (para robustez)
r18 <- aggregate(t ~ cod + ciudad, data = fl[substr(fl$mes, 1, 4) == "2018", ], FUN = sum)
r18 <- data.frame(cod = r18$cod, ciudad = r18$ciudad, R = log1p(r18$t), R01 = as.numeric(r18$t > 0))
poner_rutas <- function(D) { D <- merge(D, r18, by = c("cod", "ciudad"), all.x = TRUE); D$R[is.na(D$R)] <- 0; D$R01[is.na(D$R01)] <- 0; D }

# eventos x horas de viaje y x origen en el sur (nariño, putumayo, cauca); ampliar = un mes antes y despues
eventos <- list(minga = c("2019-03", "2019-04"), covid = c("2020-04", "2020-05"), paro = c("2021-05", "2021-06")); d$sur <- as.numeric(d$depto %in% c("Nariño", "Putumayo", "Cauca"))
marcar <- function(D, ampliar = FALSE) {
  for (e in names(eventos)) { ms <- eventos[[e]]; if (ampliar) ms <- c(mes_mas(ms[1], -1), ms, mes_mas(ms[2], 1))
  E <- as.numeric(D$mes %in% ms); D[[paste0(e, "_x_lh")]] <- E * D$ln_horas; D[[paste0(e, "_x_sur")]] <- E * D$sur; D[[e]] <- E }
  D$evento <- as.numeric(D$minga + D$covid + D$paro > 0); D
}
d <- marcar(poner_rutas(d)); expo <- c(paste0(names(eventos), "_x_lh"), paste0(names(eventos), "_x_sur"))

# las tres versiones: variables, efectos fijos y muestra de cada una
base <- c("ln_horas", "mismo", "cosP", "cosP_l1", "rel_l1", "rel_x_cosP"); xp <- c("cosP", "cosP_l1", "rel_l1", "rel_x_cosP")
vend <- function(x) x[ave(x$t, x$cod, FUN = sum) > 0, ]; pares <- function(x) x[ave(x$t, x$par, FUN = sum) > 0, ]   # municipios que vendieron / rutas con envios
version <- list("(1) Potencial" = list(filtro = vend, x = base, fe = c("cod", "ciudad", "mes")),
"(2) Rutas previas" = list(filtro = vend, x = c(base, "R"), fe = c("cod", "ciudad", "mes")),
"(3) Misma ruta" = list(filtro = pares, x = xp, fe = c("par", "mes")))

# estima una version; con_var quita variables que no cambian en la muestra
con_var <- function(D, x) x[vapply(x, function(v) length(unique(D[[v]])) > 1, logical(1))]
estimar <- function(D, k, eventos_si = TRUE, fe_extra = NULL, cluster = "cod", quitar = NULL, agregar = NULL) {
  s <- version[[k]]; D <- s$filtro(D); x <- setdiff(con_var(D, c(s$x, agregar, if (eventos_si) expo)), quitar); ppml_fe(D, x, c(s$fe, fe_extra), cluster = cluster)
}

# descripcion de la muestra
ds <- vend(d);muestra <- data.frame(concept = NULL)
muestra <- data.frame(concepto = c("Periodo", "Municipios", "Ciudades", "Observaciones (versiones 1 y 2)", "Observaciones positivas",
"Rutas con algún envío (versión 3)", "Observaciones (versión 3)", "Toneladas", "Rutas con envíos en 2018"),
valor = c(paste(min(ds$mes), "a", max(ds$mes)), length(unique(ds$cod)), length(unique(ds$ciudad)), nrow(ds), sum(ds$t > 0),
length(unique(pares(d)$par)), nrow(pares(d)), round(sum(ds$t)), length(unique(ds$par[ds$R > 0]))))

# estimacion, tabla de coefs, resumen y efecto del precio segun la cosecha
est <- list(); for (k in names(version)) { message("Estimando ", k); est[[k]] <- estimar(d, k) }
wald <- function(m, v) { v <- intersect(v, names(m$b)); if (!length(v)) return(NA); b <- m$b[v]; pchisq(drop(t(b) %*% solve(m$V[v, v]) %*% b), length(v), lower.tail = FALSE) }
tabla2 <- do.call(rbind, lapply(names(est), function(k) cbind(modelo = k, est[[k]]$tabla))); tabla2$sig <- estrellas(tabla2$p)
tabla2$cambio_pct <- ifelse(tabla2$variable %in% paste0(names(eventos), "_x_sur"), 100 * (exp(tabla2$coef) - 1), NA)
resumen <- data.frame(modelo = names(est), n = sapply(est, `[[`, "n"), quitadas = sapply(est, `[[`, "quitadas"), pseudo_r2 = sapply(est, `[[`, "pseudo_r2"),
wald_eventos_p = sapply(est, wald, v = expo), row.names = NULL)
efectos <- do.call(rbind, lapply(names(est), function(k) cbind(modelo = k, efecto_precio(est[[k]]))))

# supuestos: reset, park con positivos, autocorrelacion de residuos y errores por municipio y ciudad
validar <- function(k) {
  s <- version[[k]]; m <- est[[k]]; D <- s$filtro(d); x <- con_var(D, c(s$x, expo)); D <- D[m$keep, ]; mu <- m$mu
  Dr <- D; Dr$xb2 <- log(mu)^2; rs <- ppml_fe(Dr, c(x, "xb2"), s$fe)$tabla; rs <- rs[rs$variable == "xb2", ]
  e2 <- (D$t - mu)^2; pos <- D$t > 0 & e2 > 0; D$res <- (D$t - mu) / sqrt(mu); o <- order(D$par, D$mes); l1 <- ave(D$res[o], D$par[o], FUN = function(v) c(NA, head(v, -1)))
  mw <- ppml_fe(s$filtro(d), x, s$fe, cluster = c("cod", "ciudad"))$tabla
  data.frame(modelo = k, convergio = m$converged, obs_quitadas = m$quitadas, pct_ceros = 100 * mean(D$t == 0), reset_p = rs$p,
  park_lambda_positivos = unname(coef(lm(log(e2[pos]) ~ log(mu[pos])))[2]), autocorrelacion = cor(D$res[o], l1, use = "complete.obs"),
  theta2_p = m$tabla$p[m$tabla$variable == "rel_x_cosP"], theta2_p_municipio_ciudad = mw$p[mw$variable == "rel_x_cosP"])
}
validacion <- do.call(rbind, lapply(names(version), validar))
validacion$diagnostico <- with(validacion, ifelse(!convergio, "No converge", ifelse(reset_p < 0.05, "Viola RESET: forma funcional",
ifelse(park_lambda_positivos < 0.5 | park_lambda_positivos > 1.5, "Varianza lejos de la de Poisson", ifelse(abs(autocorrelacion) > 0.3, "Autocorrelación alta", "Cumple")))))

# robustez: 11 variantes para cada version
con_rezago <- function(D, k) { D$rel_l1 <- D[[paste0("rel_l", k)]]; D$rel_x_cosP <- D$rel_l1 * D$cosP; D[!is.na(D$rel_l1), ] }
variantes <- list("Sin eventos"= function(k) estimar(d, k, eventos_si = FALSE),"Ruta previa como dicótoma 2018"= function(k) estimar(d, k, quitar = "R", agregar = if (k == "(2) Rutas previas") "R01"),
"Rezago del precio 0" = function(k) estimar(con_rezago(d, 0), k),"Rezago del precio 2" = function(k) estimar(con_rezago(d, 2), k),
"Ventanas de evento ±1 mes" = function(k) estimar(marcar(d, TRUE), k),"Sin los 6 meses de evento" = function(k) estimar(d[d$evento == 0, ], k, eventos_si = FALSE),
"Sin Putumayo"= function(k) estimar(d[d$depto != "Putumayo", ], k),"Sin Nariño"  = function(k) estimar(d[d$depto != "Nariño", ], k),"Efecto fijo ciudad × mes del año" = function(k) estimar(d, k, fe_extra = "ciudad_mm", quitar = "mismo"),
"Sin Bogotá" = function(k) estimar(d[d$ciudad != "Bogotá", ], k),"Sin Medellín" = function(k) estimar(d[d$ciudad != "Medellín", ], k))

robustez <- NULL
for (k in names(version)) {
  r <- c(list("Principal" = est[[k]]), lapply(names(variantes), function(v) { message("Robustez ", k, ": ", v); variantes[[v]](k) })); names(r) <- c("Principal", names(variantes))
  robustez <- rbind(robustez, do.call(rbind, lapply(names(r), function(v) {
  tb <- r[[v]]$tabla; g <- function(z, c = "coef") if (z %in% tb$variable) tb[[c]][tb$variable == z] else NA
  data.frame(modelo = k, prueba = v, n = r[[v]]$n, theta1 = g("rel_l1"), theta2 = g("rel_x_cosP"), p_theta2 = g("rel_x_cosP", "p"), cosecha = g("cosP"),
  ln_horas = g("ln_horas"), R = g("R"), R01 = g("R01"), minga_x_sur = g("minga_x_sur"), paro_x_lh = g("paro_x_lh"))
  })))
}

robustez$sig <- estrellas(robustez$p_theta2)

# --------------  TABLA SUPLEMENTARIA 5 --------------------- #

filas <- c(ln_horas = "ln H_ij (β2)", mismo = "M_ij (β3)", R = "R_ij, ln(1 + t de 2018) (λ)", cosP = "C_it (γ1)", cosP_l1 = "C_i,t-1 (γ2)", rel_l1 = "P_j,t-1 (θ1)",rel_x_cosP = "P_j,t-1 × C_it (θ2)", minga_x_lh = "Minga × ln H_ij (ω1)", covid_x_lh = "Covid × ln H_ij (ω1)", paro_x_lh = "Paro × ln H_ij (ω1)",
minga_x_sur = "Minga × Sur_i (ω2)", covid_x_sur = "Covid × Sur_i (ω2)", paro_x_sur = "Paro × Sur_i (ω2)")
celda <- function(m, v) { tb <- m$tabla; if (!v %in% tb$variable) return(NA); i <- tb$variable == v; sprintf("%.2f%s (%.2f)", tb$coef[i], estrellas(tb$p[i]), tb$ee[i]) }
tabla_art <- data.frame(Variable = unname(filas), check.names = FALSE, "Potencial (1)" = sapply(names(filas), function(v) celda(est[[1]], v)),
"Rutas previas (2)" = sapply(names(filas), function(v) celda(est[[2]], v)), "Misma ruta (3)" = sapply(names(filas), function(v) celda(est[[3]], v)))

# — = no entra en esa version, EF = lo absorbe el efecto fijo de ruta
tabla_art[is.na(tabla_art[[2]]), 2] <- "—"; tabla_art[is.na(tabla_art[[3]]), 3] <- "—"; tabla_art[is.na(tabla_art[[4]]), 4] <- "EF"; tabla_art[tabla_art$Variable == "R_ij, ln(1 + t de 2018) (λ)", 2] <- "—"
pie <- function(m, fe) c(fe, m$n, sprintf("%.2f", m$pseudo_r2), sprintf("%.3f", wald(m, expo)))
tabla_art <- rbind(tabla_art, data.frame(Variable = c("Efectos fijos", "Observaciones", "Pseudo R²", "Wald eventos (p)"), check.names = FALSE,
"Potencial (1)" = pie(est[[1]], "Municipio, ciudad, mes"), "Rutas previas (2)" = pie(est[[2]], "Municipio, ciudad, mes"), "Misma ruta (3)" = pie(est[[3]], "Ruta, mes")))
guardar(tabla_art, "s5_tabla2_articulo.xlsx"); guardar(muestra, "s5_muestra.xlsx"); guardar(tabla2, "TableS5_panel_A.xlsx"); guardar(resumen, "s5_resumen.xlsx")
guardar(efectos, "s5_efecto_precio_cosecha.xlsx"); guardar(validacion, "TableS5_panel_B.xlsx"); guardar(robustez, "TableS5_panel_C.xlsx")

# fig 5: reparto predicho vs registrado de cada municipio, coincidencia = suma de min(predicho, registrado)
reparto <- function(k) {
  s <- version[[k]]; D <- s$filtro(d); D <- D[est[[k]]$keep, ]; D$mu <- est[[k]]$mu
  g <- aggregate(cbind(t = D$t, mu = D$mu), by = list(cod = D$cod, ciudad = D$ciudad), FUN = sum)
  g$obs <- g$t / ave(g$t, g$cod, FUN = sum); g$pred <- g$mu / ave(g$mu, g$cod, FUN = sum); g <- g[is.finite(g$obs), ]
  ov <- aggregate(cbind(overlap = pmin(g$obs, g$pred), t = g$t), by = list(cod = g$cod), FUN = sum)
  # total nacional ponderado por toneladas y valor de sibundoy (86749)
  list(g = g, weighted = sum(ov$overlap * ov$t) / sum(ov$t), sib = ov$overlap[ov$cod == "86749"])
}
fit_alloc <- lapply(names(version)[1:2], reparto); names(fit_alloc) <- names(version)[1:2]
overlap <- data.frame(model = names(fit_alloc), weighted_overlap_all = sapply(fit_alloc, `[[`, "weighted"), overlap_sibundoy = sapply(fit_alloc, `[[`, "sib"), row.names = NULL)
guardar(overlap, "s5_allocation_overlap.xlsx")


# -- Figura 5 -- #
# participacion de cada ciudad en el frijol de sibundoy: registrada y predicha por las versiones 1 y 2
g1 <- fit_alloc[[1]]$g; g2 <- fit_alloc[[2]]$g
sib <- merge(g1[g1$cod == "86749", c("ciudad", "obs", "pred")], g2[g2$cod == "86749", c("ciudad", "pred")], by = "ciudad")
names(sib) <- c("ciudad", "recorded", "pred_potential", "pred_previous_routes"); sib <- sib[order(-sib$recorded, -sib$pred_potential), ]
guardar(sib, "fig5_sibundoy_shares.xlsx")

# ------------------------------------------------------------ #
#                 PRUEBAS ESTADÍSTICAS: TABLA S1               #
# ------------------------------------------------------------ #


# pruebas de la tabla S1 (urca y tseries); semilla fija para las simulaciones del panel
library(urca); set.seed(20261214)
s <- read_data("b1_series_nacionales.csv"); s <- s[s$mes <= "2026-09", ]; mo <- s$mes; real <- function(v) v / s$ipc

# las 15 series de H1: 3 nacionales en real y frijol, dap y 10-30-10 de 4 regiones
reg <- lapply(REGIONS[1:4], regional_series, months = mo)
SER <- list("National bean (real)" = real(s$frijol4), "National DAP (real)" = real(s$dap), "National 10-30-10 (real)" = real(s$f103010))
for (r in names(reg)) { SER[[paste(r, "bean")]] <- reg[[r]]$bean; SER[[paste(r, "DAP")]] <- reg[[r]]$dap; SER[[paste(r, "10-30-10")]] <- reg[[r]]$npk }

# valores criticos de mackinnon (2010) al 1, 5 y 10%
MK <- list(n1 = list(c  = rbind(c(-3.43035, -6.5393, -16.786, -79.433), c(-2.86154, -2.8903, -4.234, -40.04), c(-2.56677, -1.5384, -2.809, 0)),
ct = rbind(c(-3.95877, -9.0531, -28.428, -134.155), c(-3.41049, -4.3904, -9.036, -45.374), c(-3.12705, -2.5856, -3.925, -22.38))),
n2 = list(c  = rbind(c(-3.89644, -10.9519, -33.527, 0), c(-3.33613, -6.1101, -6.823, 0), c(-3.04445, -4.2412, -2.72, 0))))
mk_cv <- function(tab, T) as.vector(tab %*% c(1, 1 / T, 1 / T^2, 1 / T^3))
crit <- function(t, cv) if (t < cv[1]) "1%" else if (t < cv[2]) "5%" else if (t < cv[3]) "10%" else "not rejected"

# adf con rezagos elegidos por aic (misma regla que arch en python)
adf_reg <- function(y, p, trend, start = p + 2) {
n <- length(y); dy <- diff(y); idx <- start:n; X <- cbind(ylag = y[idx - 1])
  if (trend %in% c("c", "ct")) X <- cbind(X, const = 1); if (trend == "ct") X <- cbind(X, tr = idx); if (p > 0) for (k in 1:p) X <- cbind(X, dy[idx - 1 - k])
  m <- lm.fit(X, dy[idx - 1]); e <- m$residuals; N <- length(e); k <- ncol(X); V <- sum(e^2) / (N - k) * solve(crossprod(X))
  list(t = m$coefficients[1] / sqrt(V[1, 1]), aic = N * log(sum(e^2) / N) + 2 * k, nobs = N)
}
adf_test <- function(y, trend = "c", max_lags = 12) {
  aic <- sapply(0:max_lags, function(p) adf_reg(y, p, trend, start = max_lags + 2)$aic); p <- which.min(aic) - 1; r <- adf_reg(y, p, trend)
  list(stat = unname(r$t), lags = p, cv = if (trend == "n") c(-2.56574, -1.941, -1.61682) else mk_cv(MK$n1[[trend]], r$nobs))
}
# kpss con ancho de banda automatico
kpss_test <- function(y, trend = "c") {
  n <- length(y); tt <- seq_len(n); u <- if (trend == "c") y - mean(y) else resid(lm(y ~ tt)); cl <- floor(n^(2 / 9)); s0 <- sum(u^2) / n; s1 <- 0
  for (i in seq_len(cl)) { rp <- sum(u[(i + 1):n] * u[1:(n - i)]) / (n / 2); s0 <- s0 + rp; s1 <- s1 + i * rp }
  L <- min(n, floor(1.1447 * ((s1 / s0)^2)^(1 / 3) * n^(1 / 3))); lam <- sum(u^2) / n
  for (i in seq_len(L)) lam <- lam + 2 * (1 - i / (L + 1)) * sum(u[(i + 1):n] * u[1:(n - i)]) / n
  stat <- sum(cumsum(u)^2) / n^2 / lam; cv <- if (trend == "c") c(0.739, 0.463, 0.347) else c(0.216, 0.146, 0.119)
  list(stat = stat, lags = L, reject = if (stat > cv[1]) "1%" else if (stat > cv[2]) "5%" else if (stat > cv[3]) "10%" else "not rejected")
}

# (a) raices unitarias: adf, pp, df-gls, kpss y zivot-andrews, en niveles y en diferencias
ur_row <- function(nm, y, form) {
  tr <- if (form == "level") "ct" else "c"; mdl <- ifelse(tr == "ct", "trend", "constant"); a <- adf_test(y, tr); kp <- kpss_test(y, tr)
  pp <- ur.pp(y, type = "Z-tau", model = mdl, use.lag = ceiling(12 * (length(y) / 100)^0.25)); gl <- ur.ers(y, type = "DF-GLS", model = mdl, lag.max = 4)
  out <- data.frame(series = nm, form = form, n = length(y), ADF = a$stat, ADF_lags = a$lags, ADF_reject = crit(a$stat, a$cv),
  PP = pp@teststat, PP_reject = crit(pp@teststat, pp@cval[1, ]), DFGLS = gl@teststat, DFGLS_reject = crit(gl@teststat, gl@cval[1, ]),
   KPSS = kp$stat, KPSS_lags = kp$lags, KPSS_reject_stationarity = kp$reject, row.names = NULL)
  
  # zivot-andrews solo en niveles, con quiebre en intercepto y tendencia
  if (form == "level") { za <- ur.za(y, model = "both", lag = a$lags); out$ZA <- za@teststat; out$ZA_reject <- crit(za@teststat, za@cval); out$ZA_break <- mo[za@bpoint] }
  else { out$ZA <- NA; out$ZA_reject <- NA; out$ZA_break <- NA }
  out
}
UR <- do.call(rbind, lapply(names(SER), function(nm) { y <- log(SER[[nm]]); rbind(ur_row(nm, y, "level"), ur_row(nm, diff(y), "first difference")) }))
save_out(UR, "tableS1a_unit_root_tests.xlsx")

# (b) cointegracion engle-granger: adf sobre los residuos de frijol contra fertilizante en niveles
EG <- do.call(rbind, lapply(c("National", names(reg)), function(r) do.call(rbind, lapply(c("DAP", "10-30-10"), function(f) {
  if (r == "National") { yb <- SER[["National bean (real)"]]; xf <- SER[[paste0("National ", f, " (real)")]] } else { yb <- SER[[paste(r, "bean")]]; xf <- SER[[paste(r, f)]] }
  u <- resid(lm(log(yb) ~ log(xf))); a <- adf_test(u, "n")
  data.frame(pair = paste(r, "bean -", f), tau = a$stat, lags = a$lags, reject = crit(a$stat, mk_cv(MK$n2$c, length(u))))
}))))
save_out(EG, "tableS1b_engle_granger.xlsx")

# (c) residuos de los modelos nacionales de H1: autocorrelacion, arch, normalidad y adf
arch_lm <- function(u, q = 6) { e2 <- u^2; d <- data.frame(e2, lagmat(e2, q)[, -1])[-(1:q), ]; st <- nrow(d) * summary(lm(e2 ~ ., d))$r.squared; c(stat = st, p = pchisq(st, q, lower.tail = FALSE)) }
DG <- do.call(rbind, lapply(c(DAP = "dap", `10-30-10` = "f103010"), function(f) do.call(rbind, lapply(c(FALSE, TRUE), function(ev) {
  u <- resid(dl_model(real(s$frijol4), real(s[[f]]), mo, events = ev)$model)
  lb6 <- Box.test(u, 6, "Ljung-Box"); lb12 <- Box.test(u, 12, "Ljung-Box"); ar <- arch_lm(u, 6); jb <- tseries::jarque.bera.test(u); ad <- ur.df(u, type = "drift", lags = 12, selectlags = "AIC")
  data.frame(model = ifelse(ev, "Model 2", "Model 1"), LjungBox6_p = lb6$p.value, LjungBox12_p = lb12$p.value, ARCH_LM6_p = ar[["p"]],
             JarqueBera_p = jb$p.value, ADF_resid = ad@teststat[1], ADF_resid_reject = crit(ad@teststat[1], ad@cval[1, ]))
}))))
DG <- cbind(fertiliser = rep(c("DAP", "10-30-10"), each = 2), DG); save_out(DG, "tableS1c_residual_diagnostics.xlsx")

# (d) raiz unitaria en panel: dickey-fuller por municipio y distribucion nula simulada para T = 14 (20.000 caminatas)
df_t <- function(y, trend) {
  dy <- diff(y); yl <- head(y, -1); X <- if (trend == "ct") cbind(1, seq_along(dy), yl) else cbind(1, yl)
  b <- solve(crossprod(X), crossprod(X, dy)); e <- dy - X %*% b; V <- sum(e^2) / (length(dy) - ncol(X)) * solve(crossprod(X)); b[ncol(X)] / sqrt(V[ncol(X), ncol(X)])
}

MOM <- list(); null_dist <- function(trend, TT) { key <- paste(trend, TT); if (is.null(MOM[[key]])) MOM[[key]] <<- replicate(20000, df_t(cumsum(rnorm(TT)), trend)); MOM[[key]] }
# ips, maddala-wu y choi con los valores p simulados
panel_tests <- function(W, trend = "c") {
  W <- W[apply(W, 1, function(r) all(is.finite(r)) && sd(r) > 1e-9 && sum(abs(diff(r))) > 1e-9), , drop = FALSE]
  ts <- apply(W, 1, df_t, trend = trend); ts <- ts[is.finite(ts)]; N <- length(ts); sims <- null_dist(trend, ncol(W))
  ips <- sqrt(N) * (mean(ts) - mean(sims)) / sd(sims) * sqrt((length(sims) - 1) / length(sims))
  pv <- pmin(pmax(vapply(ts, function(t) mean(sims <= t), numeric(1)), 1e-6), 1 - 1e-6); fisher <- -2 * sum(log(pv)); z <- sum(qnorm(pv)) / sqrt(N)
  data.frame(N = N, T = ncol(W), tbar = mean(ts), IPS_W = ips, IPS_p = pnorm(ips), MaddalaWu = fisher, MaddalaWu_p = pchisq(fisher, 2 * N, lower.tail = FALSE),
             Choi_Z = z, Choi_p = pnorm(z), share_reject_5pct = mean(pv < 0.05))
}
# panel balanceado: municipios con los 14 semestres 2019A-2025B, sin estacionalidad (promedio por municipio y tipo de semestre)
p <- read_data("b2_panel_eva_frijol.csv", colClasses = c(cod = "character")); p$per <- paste0(p$ano, p$sem)
p <- p[p$ano >= 2018 & !is.na(p$rend) & p$rend >= 0.1 & p$rend <= 6 & p$area_sembrada > 0, ]; p <- p[ave(p$rend, p$cod, FUN = length) >= 8, ]; p <- p[p$ano >= 2019, ]
pers14 <- sort(unique(p$per)); bal <- names(which(table(p$cod) == length(pers14))); b <- p[p$cod %in% bal, ]; b <- b[order(b$cod, b$per), ]
b$la <- log(b$area_sembrada); b$lr <- log(b$rend); for (v in c("la", "lr")) b[[paste0(v, "_sa")]] <- b[[v]] - ave(b[[v]], b$cod, b$sem) + ave(b[[v]], b$cod)
wide <- function(v) { W <- matrix(b[[v]], ncol = length(pers14), byrow = TRUE); rownames(W) <- unique(b$cod); W }; cdm <- function(W) sweep(W, 2, colMeans(W))
# niveles con constante y con tendencia, y primeras diferencias; cada una con y sin quitar el promedio de cada semestre
etiq <- c(la_sa = "Log planted area (seasonally adjusted)", lr_sa = "Log yield (seasonally adjusted)"); PU <- list()
for (vn in names(etiq)) {
  v <- etiq[[vn]]; W <- wide(vn); D <- t(apply(W, 1, diff))
  for (tr in c("c", "ct")) for (dm in c(FALSE, TRUE)) PU[[length(PU) + 1]] <- cbind(variable = v, form = "Level", trend = tr, demeaned = dm, panel_tests(if (dm) cdm(W) else W, tr))
  for (dm in c(FALSE, TRUE)) PU[[length(PU) + 1]] <- cbind(variable = v, form = "First difference", trend = "c", demeaned = dm, panel_tests(if (dm) cdm(D) else D, "c"))
}
PU <- do.call(rbind, PU); save_out(PU, "tableS1d_panel_unit_root.xlsx")

# las mismas pruebas sobre los residuos de H2 (dap nacional, modelos 1 y 2)
bb <- panel_h2[panel_h2$ano >= 2019 & panel_h2$cod %in% bal, ]; bb <- bb[order(bb$cod, bb$per), ]; RT <- list()
for (y in c("la", "lr")) for (k in c("M1", "M2")) {
  x <- c("lDAP0", "lDAP1", if (k == "M1") C1 else C2); Y <- demean(bb[[y]], bb$cod); X <- demean(as.matrix(bb[, x]), bb$cod)
  u <- drop(Y - X %*% solve(crossprod(X), crossprod(X, Y)))
  RT[[length(RT) + 1]] <- cbind(equation = ifelse(y == "la", "Planted area", "Yield"), model = k, panel_tests(matrix(u, ncol = length(pers14), byrow = TRUE), "c"))
}
RT <- do.call(rbind, RT); save_out(RT, "tableS1d_panel_residual_tests.xlsx")

# ------------------------------------------------------------ #
#                      DATOS DE LA FIGURA 4                    #
# ------------------------------------------------------------ #

# Fig. 4a: brecha del precio del bolón, Corabastos frente a Popayán
pm <- read_data("b1_precios_frijol_mercado.csv");bol <- pm[pm$producto == "Fríjol bolón", ]
bog <- bol[grepl("Corabastos", bol$mercado), c("mes", "precio")];pop <- bol[grepl("^Popayán", bol$mercado), c("mes", "precio")]
gap <- merge(aggregate(precio ~ mes, bog, mean), aggregate(precio ~ mes, pop, mean), by = "mes", suffixes = c("_bogota", "_popayan"))
gap <- gap[gap$mes <= "2026-12", ];gap$gap_pct <- 100 * (gap$precio_bogota / gap$precio_popayan - 1)
gap$month <- as.integer(substr(gap$mes, 6, 7));fig4a <- aggregate(gap_pct ~ month, gap, mean)
save_out(fig4a, "fig4a_bolon_price_gap_by_month.xlsx")

# Fig. 4b: frijol registrado con origen en Putumayo, 2024 a oct-2026
# Toneladas de cada mes del año divididas por el número de años de la ventana que
# incluyen ese mes (3 para enero-octubre, 2 para noviembre-diciembre). Los meses
# sin registro cuentan como cero.
fl <- read_data("b3_flujos_municipio_ciudad_mes_2018_2026.csv", colClasses = c(cod = "character"))
put <- fl[substr(fl$cod, 1, 2) == "86" & fl$mes >= "2024-01" & fl$mes <= "2026-10", ]
pm_ <- aggregate(t ~ mes, put, sum); pm_$month <- as.integer(substr(pm_$mes, 6, 7))
tot <- aggregate(t ~ month, pm_, sum);years <- ifelse(1:12 <= 10, 3, 2)
fig4b <- data.frame(month = 1:12, t = 0); fig4b$t[tot$month] <- tot$t; fig4b$t <- fig4b$t / years
save_out(fig4b, "fig4b_putumayo_tonnes_by_month.xlsx")


