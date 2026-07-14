###############################################################
# ARCHIVO FINAL PARA ENTREGA
# Requisito cumplido: script reproducible (.R) con semilla fijada
# y comentarios exhaustivos. Para ejecutarlo, coloque este archivo
# en la misma carpeta que DATOS_ABIERTOS_ENIGHUR.zip y corra todo
# desde RStudio. El script genera automáticamente resultados_G3.
###############################################################

###############################################################
#-----------UNIVERSIDAD CENTRAL DEL ECUADOR-------------------#
#----------FACULTAD DE CIENCIAS ECONOMICAS-------------------#
#---------CARRRERA DE ESTADISTICA--------------------------#
#----------ANALISIS MULTIVARIANTE I----------------------#
#-----------GRUPO N°3-----------------------------------#
#-----------REGRESIÓN MULTIPLE-----------------------#
# BASE DE DATOS: ENIGHUR 2025 / 2026
#
# Hipótesis de investigación:
# El gasto mensual en alimentos del hogar está determinado
# significativamente por el ingreso total, el tamaño del hogar,
# el nivel educativo del jefe/a de hogar, la zona de residencia
# y el acceso a tarjeta de crédito, controlando por región natural.
###############################################################

###############################
# 0. CONFIGURACIÓN INICIAL
###############################

set.seed(12345)
options(scipen = 999)

# Mostrar gráficos en la pestaña "Plots" de RStudio.
# TRUE  = además de guardar los gráficos en PNG, también los muestra en el panel Plots.
# FALSE = solo guarda los gráficos en la carpeta resultados_G3/graficos.
mostrar_graficos_en_rstudio <- TRUE

# Mostrar resultados en la consola de RStudio.
# TRUE  = imprime en consola tablas, pruebas, modelos e interpretaciones automáticas.
# FALSE = solo guarda los resultados como archivos CSV/PNG/RDS.
mostrar_resultados_en_consola <- TRUE

# Abrir tablas en pestañas tipo hoja de datos con View().
# Recomendación: dejar FALSE para no abrir demasiadas pestañas.
# Cambia a TRUE si también quieres ver las tablas en el visor de datos de RStudio.
abrir_tablas_en_rstudio <- FALSE

# Función auxiliar para separar visualmente los resultados impresos en consola.
mostrar_titulo <- function(texto) {
  if (isTRUE(mostrar_resultados_en_consola)) {
    cat("\n", paste(rep("=", 70), collapse = ""), "\n", sep = "")
    cat(texto, "\n")
    cat(paste(rep("=", 70), collapse = ""), "\n", sep = "")
  }
}

# Función auxiliar para imprimir tablas completas o resumidas en consola.
mostrar_tabla <- function(tabla, titulo = "Resultado", n = 20) {
  if (isTRUE(mostrar_resultados_en_consola)) {
    mostrar_titulo(titulo)
    print(utils::head(tabla, n))
    if (nrow(as.data.frame(tabla)) > n) {
      cat("\nNota: se muestran las primeras", n, "filas de", nrow(as.data.frame(tabla)), "filas.\n")
    }
  }
}

# PAQUETES
# Corrección importante:
# Se eliminó el paquete MVN porque en algunos equipos Windows aparece bloqueado
# por Control de aplicaciones al intentar cargar energy.dll.
# El test de Mardia se calcula manualmente en este script, por lo que MVN no es necesario.

paquetes <- c(
  "tidyverse",   # Manipulación y gráficos
  "readr",       # Lectura de CSV
  "janitor",     # Tablas limpias
  "car",         # VIF
  "lmtest",      # Breusch-Pagan
  "sandwich",    # Errores estándar robustos
  "broom",       # Tablas de modelos
  "MASS",        # ginv y Box-Cox; se usa con MASS::, no se carga con library()
  "naniar",      # Little MCAR, si está disponible
  "corrplot"     # Matriz de correlaciones gráfica
)

instalar <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(instalar) > 0) {
  install.packages(instalar, dependencies = TRUE)
}

# Cargar paquetes sin detener todo el script si alguno opcional falla.
paquetes_carga <- c("tidyverse", "readr", "janitor", "car", "lmtest", "sandwich", "broom", "corrplot")
invisible(lapply(paquetes_carga, function(p) {
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}))

# No se carga MASS para evitar que MASS::select enmascare dplyr::select.
# Cuando se necesite Box-Cox, se usará MASS::boxcox directamente.

# Carpeta donde está el ZIP.
# Recomendación: coloca este script en la misma carpeta donde está DATOS_ABIERTOS_ENIGHUR.zip
ruta_base <- getwd()
ruta_zip  <- file.path(ruta_base, "DATOS_ABIERTOS_ENIGHUR.zip")

# Carpeta de extracción y resultados
carpeta_datos      <- file.path(ruta_base, "datos_enighur")
carpeta_resultados <- file.path(ruta_base, "resultados_G3")
carpeta_graficos   <- file.path(carpeta_resultados, "graficos")

if (!dir.exists(carpeta_datos)) dir.create(carpeta_datos, recursive = TRUE)
if (!dir.exists(carpeta_resultados)) dir.create(carpeta_resultados, recursive = TRUE)
if (!dir.exists(carpeta_graficos)) dir.create(carpeta_graficos, recursive = TRUE)

# Extraer el ZIP solo si todavía no está extraído
if (file.exists(ruta_zip)) {
  if (length(list.files(carpeta_datos, recursive = TRUE)) == 0) {
    unzip(ruta_zip, exdir = carpeta_datos)
  }
} else {
  stop("No se encontró DATOS_ABIERTOS_ENIGHUR.zip en la carpeta de trabajo. Coloca el ZIP junto al script o cambia ruta_base.")
}

# Buscar automáticamente los archivos necesarios
archivo_hogares <- list.files(
  carpeta_datos,
  pattern = "ENIGHUR25_HOGARES_AGREGADOS\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)[1]

archivo_personas <- list.files(
  carpeta_datos,
  pattern = "ENIGHUR2025_PERSONAS_INGRESOS\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)[1]

if (is.na(archivo_hogares)) stop("No se encontró ENIGHUR25_HOGARES_AGREGADOS.csv")
if (is.na(archivo_personas)) stop("No se encontró ENIGHUR2025_PERSONAS_INGRESOS.csv")

###############################
# FUNCIONES AUXILIARES
###############################

# Conversión robusta de números con coma decimal.
# Ejemplo: "607,61" -> 607.61
# Ejemplo: "136,74183814568" -> 136.74183814568
convertir_num <- function(x) {
  readr::parse_double(
    as.character(x),
    locale = readr::locale(decimal_mark = ",", grouping_mark = "."),
    na = c("", " ", "NA", "NaN", "NULL")
  )
}

# Mardia manual para evitar dependencia del paquete MVN.
# Variables de entrada: matriz o data frame numérico sin NA.
mardia_manual <- function(data) {
  X <- as.matrix(data)
  X <- X[complete.cases(X), , drop = FALSE]
  n <- nrow(X)
  p <- ncol(X)
  
  if (n <= p + 1) {
    stop("No hay suficientes observaciones para calcular Mardia.")
  }
  
  S <- stats::cov(X)
  if (det(S) == 0) {
    S_inv <- MASS::ginv(S)
  } else {
    S_inv <- solve(S)
  }
  
  Xc <- scale(X, center = TRUE, scale = FALSE)
  D <- Xc %*% S_inv %*% t(Xc)
  
  b1p <- mean(D^3)
  chi_skew <- n * b1p / 6
  gl_skew <- p * (p + 1) * (p + 2) / 6
  p_skew <- 1 - pchisq(chi_skew, df = gl_skew)
  
  d_diag <- diag(D)
  b2p <- mean(d_diag^2)
  esperado <- p * (p + 2)
  varianza <- 8 * p * (p + 2) / n
  z_kurt <- (b2p - esperado) / sqrt(varianza)
  p_kurt <- 2 * (1 - pnorm(abs(z_kurt)))
  
  tibble::tibble(
    n = n,
    p_variables = p,
    asimetria_mardia_b1p = b1p,
    chi_cuadrado_asimetria = chi_skew,
    gl_asimetria = gl_skew,
    p_valor_asimetria = p_skew,
    decision_asimetria_5pct = ifelse(p_skew <= 0.05, "Rechaza normalidad multivariante por asimetria", "No rechaza por asimetria"),
    curtosis_mardia_b2p = b2p,
    z_curtosis = z_kurt,
    p_valor_curtosis = p_kurt,
    decision_curtosis_5pct = ifelse(p_kurt <= 0.05, "Rechaza normalidad multivariante por curtosis", "No rechaza por curtosis")
  )
}

###############################
# 1. CARGA DE BASES
###############################

# Corrección del warning de lectura:
# Se lee la base de hogares como texto y luego se convierten manualmente las variables numéricas.
# Esto evita problemas de parsing por coma decimal.

hogares_raw <- readr::read_delim(
  file = archivo_hogares,
  delim = ";",
  locale = readr::locale(encoding = "UTF-8"),
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE,
  progress = FALSE
)

hogares <- hogares_raw %>%
  dplyr::select(
    Identif_upm, Identif_hog, Fexp, estrato, AREA, REGION,
    NUMPERS, nivins_j, ing_cor_tot, g11, d1
  ) %>%
  dplyr::mutate(
    Fexp = convertir_num(Fexp),
    AREA = as.integer(convertir_num(AREA)),
    REGION = as.integer(convertir_num(REGION)),
    NUMPERS = convertir_num(NUMPERS),
    nivins_j = as.integer(convertir_num(nivins_j)),
    ing_cor_tot = convertir_num(ing_cor_tot),
    g11 = convertir_num(g11),
    d1 = convertir_num(d1)
  )

# Base de personas.
# Corrección importante:
# Se une por Identif_hog, no por Identif_upm.
# En PERSONAS_INGRESOS, Identif_upm puede leerse en notación científica o quedar alterado.
# Identif_hog es único a nivel de hogar y sirve para construir la tarjeta de crédito.

personas_tarjeta <- readr::read_csv(
  file = archivo_personas,
  locale = readr::locale(encoding = "Latin1"),
  col_select = c(Identif_hog, PA52A_1, PA52B_1),
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE,
  progress = FALSE
)

###############################
# 2. CONSTRUCCIÓN DE VARIABLES
###############################

# Crear variable de tarjeta de crédito a nivel de hogar:
# 1 = al menos una persona del hogar tiene tarjeta bancaria/cooperativa o comercial.
# 0 = ningún miembro del hogar reporta tarjeta.

tarjeta_hogar <- personas_tarjeta %>%
  dplyr::mutate(
    PA52A_1 = stringr::str_trim(PA52A_1),
    PA52B_1 = stringr::str_trim(PA52B_1),
    tiene_tarjeta_persona = dplyr::if_else(PA52A_1 == "1" | PA52B_1 == "1", 1L, 0L)
  ) %>%
  dplyr::group_by(Identif_hog) %>%
  dplyr::summarise(
    tarjeta_credito = as.integer(any(tiene_tarjeta_persona == 1, na.rm = TRUE)),
    n_personas_hogar_en_base = dplyr::n(),
    .groups = "drop"
  )

niveles_edu <- sort(unique(stats::na.omit(hogares$nivins_j)))

# Unir hogares con variable de tarjeta
base_g3 <- hogares %>%
  dplyr::left_join(tarjeta_hogar, by = "Identif_hog") %>%
  dplyr::mutate(
    tarjeta_credito = tidyr::replace_na(tarjeta_credito, 0L),
    
    # Variable dependiente principal: gasto mensual en alimentos del hogar
    gasto_alimentos = g11,
    
    # Variable alternativa para sensibilidad: alimentos y bebidas no alcohólicas
    gasto_alimentos_bebidas = d1,
    
    # Variables explicativas
    ingreso_total = ing_cor_tot,
    tam_hogar = NUMPERS,
    
    # Codificación categórica
    area = factor(
      AREA,
      levels = c(1, 2),
      labels = c("Urbana", "Rural")
    ),
    region = factor(
      REGION,
      levels = c(1, 2, 3, 4),
      labels = c("Costa", "Sierra", "Amazonia", "Insular")
    ),
    
    # Nivel de instrucción del jefe/a.
    edu_jefe = factor(
      nivins_j,
      levels = niveles_edu,
      labels = paste0("Nivel_", niveles_edu)
    ),
    edu_jefe_num = as.numeric(nivins_j),
    
    tarjeta_credito = factor(
      tarjeta_credito,
      levels = c(0, 1),
      labels = c("No", "Si")
    ),
    
    # Transformaciones logarítmicas para análisis de sensibilidad.
    # log1p(x) = log(1+x). Permite conservar hogares con valor cero.
    log_gasto = dplyr::if_else(gasto_alimentos >= 0, log1p(gasto_alimentos), NA_real_),
    log_ingreso = dplyr::if_else(ingreso_total >= 0, log1p(ingreso_total), NA_real_)
  ) %>%
  dplyr::select(
    Identif_upm, Identif_hog, Fexp, estrato,
    gasto_alimentos, gasto_alimentos_bebidas,
    ingreso_total, log_ingreso, tam_hogar,
    edu_jefe, edu_jefe_num, area, tarjeta_credito, region,
    log_gasto
  )

readr::write_csv(base_g3, file.path(carpeta_resultados, "base_g3_variables_seleccionadas.csv"))

###############################
# 3. DIAGNÓSTICO DE VALORES PERDIDOS
###############################

variables_modelo <- c(
  "gasto_alimentos", "ingreso_total", "tam_hogar",
  "edu_jefe", "area", "tarjeta_credito", "region", "Fexp"
)

resumen_na <- base_g3 %>%
  dplyr::summarise(dplyr::across(
    dplyr::all_of(variables_modelo),
    list(
      n_perdidos = ~sum(is.na(.x)),
      pct_perdidos = ~round(mean(is.na(.x)) * 100, 3)
    ),
    .names = "{.col}_{.fn}"
  )) %>%
  tidyr::pivot_longer(everything(), names_to = "variable_indicador", values_to = "valor")

readr::write_csv(resumen_na, file.path(carpeta_resultados, "01_valores_perdidos.csv"))

# Prueba MCAR de Little.
# Se ejecuta solo si naniar está disponible y si hay valores perdidos.
base_mcar <- base_g3 %>% dplyr::select(dplyr::all_of(variables_modelo))

mcar_resultado <- tryCatch({
  if (!requireNamespace("naniar", quietly = TRUE)) {
    tibble::tibble(mensaje = "No se ejecutó Little MCAR: paquete naniar no disponible.")
  } else if (sum(is.na(base_mcar)) == 0) {
    tibble::tibble(mensaje = "No se ejecutó Little MCAR: no existen valores perdidos en las variables del modelo.")
  } else {
    naniar::mcar_test(base_mcar)
  }
}, error = function(e) {
  tibble::tibble(mensaje = paste("No se pudo ejecutar Little MCAR:", e$message))
})

readr::write_csv(as_tibble(mcar_resultado), file.path(carpeta_resultados, "02_prueba_mcar_little.csv"))

# Tratamiento principal: eliminación listwise justificada.
# Se conservan los hogares con información completa en las variables del modelo.

datos_modelo <- base_g3 %>%
  dplyr::filter(dplyr::if_all(dplyr::all_of(variables_modelo), ~ !is.na(.x))) %>%
  dplyr::filter(Fexp > 0)

tratamiento_na <- tibble::tibble(
  n_original = nrow(base_g3),
  n_modelo = nrow(datos_modelo)
) %>%
  dplyr::mutate(
    n_eliminados = n_original - n_modelo,
    pct_eliminados = round((n_eliminados / n_original) * 100, 3),
    tratamiento = "Eliminacion listwise en variables estrictamente requeridas para el modelo"
  )

readr::write_csv(tratamiento_na, file.path(carpeta_resultados, "03_tratamiento_valores_perdidos.csv"))

###############################
# 4. ESTADÍSTICOS DESCRIPTIVOS PONDERADOS
###############################

# Funciones auxiliares para descriptivos ponderados con Fexp

wtd_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  sum(x[ok] * w[ok]) / sum(w[ok])
}

wtd_var <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]
  w <- w[ok]
  m <- wtd_mean(x, w)
  sum(w * (x - m)^2) / sum(w)
}

wtd_quantile <- function(x, w, probs = c(0.25, 0.5, 0.75)) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]
  w <- w[ok]
  ord <- order(x)
  x <- x[ord]
  w <- w[ord]
  cw <- cumsum(w) / sum(w)
  sapply(probs, function(p) x[which(cw >= p)[1]])
}

vars_numericas <- c("gasto_alimentos", "ingreso_total", "tam_hogar")

descriptivos_ponderados <- purrr::map_dfr(vars_numericas, function(v) {
  q <- wtd_quantile(datos_modelo[[v]], datos_modelo$Fexp, probs = c(0.25, 0.5, 0.75))
  tibble::tibble(
    variable = v,
    n = sum(!is.na(datos_modelo[[v]])),
    media_ponderada = round(wtd_mean(datos_modelo[[v]], datos_modelo$Fexp), 3),
    desviacion_ponderada = round(sqrt(wtd_var(datos_modelo[[v]], datos_modelo$Fexp)), 3),
    q1_ponderado = round(q[1], 3),
    mediana_ponderada = round(q[2], 3),
    q3_ponderado = round(q[3], 3),
    minimo = min(datos_modelo[[v]], na.rm = TRUE),
    maximo = max(datos_modelo[[v]], na.rm = TRUE)
  )
})

readr::write_csv(descriptivos_ponderados, file.path(carpeta_resultados, "04_descriptivos_ponderados_numericos.csv"))

# Frecuencias ponderadas para variables categóricas
freq_ponderada <- function(data, var) {
  data %>%
    dplyr::group_by(categoria = .data[[var]]) %>%
    dplyr::summarise(
      n_muestral = dplyr::n(),
      frecuencia_ponderada = sum(Fexp, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      variable = var,
      porcentaje_ponderado = round(frecuencia_ponderada / sum(frecuencia_ponderada) * 100, 3)
    ) %>%
    dplyr::select(variable, categoria, n_muestral, frecuencia_ponderada, porcentaje_ponderado)
}

frecuencias_ponderadas <- dplyr::bind_rows(
  freq_ponderada(datos_modelo, "area"),
  freq_ponderada(datos_modelo, "region"),
  freq_ponderada(datos_modelo, "edu_jefe"),
  freq_ponderada(datos_modelo, "tarjeta_credito")
)

readr::write_csv(frecuencias_ponderadas, file.path(carpeta_resultados, "05_frecuencias_ponderadas_categoricas.csv"))

###############################
# 5. OUTLIERS UNIVARIANTES: BOXPLOTS Y TUKEY
###############################

outliers_tukey <- purrr::map_dfr(vars_numericas, function(v) {
  x <- datos_modelo[[v]]
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  riq <- q3 - q1
  li <- q1 - 1.5 * riq
  ls <- q3 + 1.5 * riq
  tibble::tibble(
    variable = v,
    q1 = q1,
    q3 = q3,
    riq = riq,
    limite_inferior = li,
    limite_superior = ls,
    n_outliers = sum(x < li | x > ls, na.rm = TRUE),
    pct_outliers = round(mean(x < li | x > ls, na.rm = TRUE) * 100, 3)
  )
})

readr::write_csv(outliers_tukey, file.path(carpeta_resultados, "06_outliers_univariantes_tukey.csv"))

# Boxplots
for (v in vars_numericas) {
  p <- ggplot2::ggplot(datos_modelo, ggplot2::aes(x = "", y = .data[[v]])) +
    ggplot2::geom_boxplot(outlier.alpha = 0.35) +
    ggplot2::labs(
      title = paste("Boxplot de", v),
      x = "",
      y = v
    ) +
    ggplot2::theme_minimal()
  
  # Mostrar el gráfico en la pestaña Plots de RStudio
  if (isTRUE(mostrar_graficos_en_rstudio)) print(p)
  
  ggplot2::ggsave(
    filename = file.path(carpeta_graficos, paste0("boxplot_", v, ".png")),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
}

###############################
# 6. OUTLIERS MULTIVARIANTES: MAHALANOBIS
###############################

vars_mahal <- c("gasto_alimentos", "ingreso_total", "tam_hogar", "edu_jefe_num")

X_mahal_base <- datos_modelo %>%
  dplyr::mutate(id_fila_modelo = dplyr::row_number()) %>%
  dplyr::select(id_fila_modelo, Identif_upm, Identif_hog, dplyr::all_of(vars_mahal)) %>%
  tidyr::drop_na()

X_mahal <- X_mahal_base %>%
  dplyr::select(dplyr::all_of(vars_mahal))

centro <- colMeans(X_mahal)
S <- stats::cov(X_mahal)

D2 <- stats::mahalanobis(X_mahal, center = centro, cov = S)
p_mahal <- ncol(X_mahal)
corte_chi <- qchisq(0.975, df = p_mahal)

mahal_resultado <- X_mahal_base %>%
  dplyr::select(id_fila_modelo, Identif_upm, Identif_hog) %>%
  dplyr::mutate(
    distancia_mahalanobis = D2,
    corte_chi_0_975 = corte_chi,
    outlier_mahalanobis = D2 > corte_chi
  )

readr::write_csv(mahal_resultado, file.path(carpeta_resultados, "07_outliers_multivariantes_mahalanobis.csv"))

resumen_mahal <- mahal_resultado %>%
  dplyr::summarise(
    n_hogares = dplyr::n(),
    p_variables = p_mahal,
    corte_chi_0_975 = corte_chi,
    n_outliers_multivariantes = sum(outlier_mahalanobis),
    pct_outliers_multivariantes = round(mean(outlier_mahalanobis) * 100, 3)
  )

readr::write_csv(resumen_mahal, file.path(carpeta_resultados, "08_resumen_mahalanobis.csv"))

# Incorporar indicador de outlier multivariante a la base de análisis
datos_modelo <- datos_modelo %>%
  dplyr::mutate(id_fila_modelo = dplyr::row_number()) %>%
  dplyr::left_join(
    mahal_resultado %>% dplyr::select(id_fila_modelo, outlier_mahalanobis),
    by = "id_fila_modelo"
  ) %>%
  dplyr::mutate(outlier_mahalanobis = tidyr::replace_na(outlier_mahalanobis, FALSE))

###############################
# 7. NORMALIDAD MARGINAL: SHAPIRO-WILK Y Q-Q PLOTS
###############################

# Shapiro-Wilk acepta máximo 5000 observaciones en R.
# Por eso, si n > 5000, se toma una muestra aleatoria reproducible.

shapiro_resultados <- purrr::map_dfr(vars_numericas, function(v) {
  x <- datos_modelo[[v]] %>% stats::na.omit()
  if (length(x) > 5000) {
    set.seed(12345)
    x <- sample(x, 5000)
  }
  prueba <- stats::shapiro.test(x)
  tibble::tibble(
    variable = v,
    n_usado = length(x),
    estadistico_W = unname(prueba$statistic),
    p_valor = prueba$p.value,
    decision_5pct = dplyr::if_else(prueba$p.value <= 0.05, "Rechaza normalidad", "No rechaza normalidad")
  )
})

readr::write_csv(shapiro_resultados, file.path(carpeta_resultados, "09_normalidad_marginal_shapiro.csv"))

# Q-Q plots para variables originales y transformadas
vars_qq <- c("gasto_alimentos", "ingreso_total", "log_gasto", "log_ingreso", "tam_hogar")

for (v in vars_qq) {
  p <- ggplot2::ggplot(datos_modelo, ggplot2::aes(sample = .data[[v]])) +
    ggplot2::stat_qq(alpha = 0.35) +
    ggplot2::stat_qq_line() +
    ggplot2::labs(
      title = paste("Q-Q plot de", v),
      x = "Cuantiles teóricos",
      y = "Cuantiles muestrales"
    ) +
    ggplot2::theme_minimal()
  
  # Mostrar el gráfico en la pestaña Plots de RStudio
  if (isTRUE(mostrar_graficos_en_rstudio)) print(p)
  
  ggplot2::ggsave(
    filename = file.path(carpeta_graficos, paste0("qqplot_", v, ".png")),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
}

###############################
# 8. NORMALIDAD MULTIVARIANTE: TEST DE MARDIA MANUAL
###############################

# Para evitar problemas de memoria con muestras grandes, Mardia se calcula
# sobre una muestra aleatoria de máximo 2000 hogares.

set.seed(12345)
base_mardia <- datos_modelo %>%
  dplyr::select(gasto_alimentos, ingreso_total, tam_hogar, edu_jefe_num) %>%
  tidyr::drop_na()

if (nrow(base_mardia) > 2000) {
  base_mardia <- base_mardia %>% dplyr::sample_n(2000)
}

mardia_resultado <- tryCatch({
  mardia_manual(base_mardia)
}, error = function(e) {
  tibble::tibble(mensaje = paste("No se pudo ejecutar Mardia manual:", e$message))
})

readr::write_csv(mardia_resultado, file.path(carpeta_resultados, "10_normalidad_multivariante_mardia.csv"))
capture.output(mardia_resultado, file = file.path(carpeta_resultados, "10_normalidad_multivariante_mardia.txt"))

###############################
# 9. MULTICOLINEALIDAD: CORRELACIÓN, VIF Y NÚMERO DE CONDICIÓN
###############################

# Matriz de correlaciones para variables numéricas
corr_vars <- datos_modelo %>%
  dplyr::select(gasto_alimentos, ingreso_total, tam_hogar, edu_jefe_num) %>%
  tidyr::drop_na()

matriz_cor <- stats::cor(corr_vars)
readr::write_csv(
  as.data.frame(matriz_cor) %>% tibble::rownames_to_column("variable"),
  file.path(carpeta_resultados, "11_matriz_correlaciones.csv")
)

# Mostrar la matriz de correlaciones en la pestaña Plots de RStudio
if (isTRUE(mostrar_graficos_en_rstudio)) {
  corrplot::corrplot(matriz_cor, method = "color", type = "upper", addCoef.col = "black", tl.cex = 0.9)
}

# Guardar la matriz de correlaciones como imagen PNG
png(file.path(carpeta_graficos, "matriz_correlaciones.png"), width = 900, height = 700)
corrplot::corrplot(matriz_cor, method = "color", type = "upper", addCoef.col = "black", tl.cex = 0.9)
dev.off()

###############################
# 10. REGRESIÓN LINEAL MÚLTIPLE
###############################

# Para los modelos logarítmicos se usa una base específica sin NA en log_gasto ni log_ingreso.
# Esto evita errores posteriores al unir residuos/fitted values.

datos_modelo_log <- datos_modelo %>%
  dplyr::filter(!is.na(log_gasto), !is.na(log_ingreso))

# Modelo 1: Regresión lineal múltiple con gasto en alimentos sin transformar
modelo_1 <- stats::lm(
  gasto_alimentos ~ ingreso_total + tam_hogar + edu_jefe + area + tarjeta_credito + region,
  data = datos_modelo
)

# Modelo 2: Regresión lineal múltiple con transformación logarítmica
modelo_2_log <- stats::lm(
  log_gasto ~ log_ingreso + tam_hogar + edu_jefe + area + tarjeta_credito + region,
  data = datos_modelo_log
)

# Modelo 3: Modelo logarítmico excluyendo outliers multivariantes
modelo_3_sin_outliers <- stats::lm(
  log_gasto ~ log_ingreso + tam_hogar + edu_jefe + area + tarjeta_credito + region,
  data = datos_modelo_log %>% dplyr::filter(outlier_mahalanobis == FALSE)
)

# Modelo 4: Modelo ponderado con factor de expansión
modelo_4_ponderado <- stats::lm(
  log_gasto ~ log_ingreso + tam_hogar + edu_jefe + area + tarjeta_credito + region,
  data = datos_modelo_log,
  weights = Fexp
)

# Guardar tablas de coeficientes
readr::write_csv(broom::tidy(modelo_1), file.path(carpeta_resultados, "12_modelo_1_coeficientes_original.csv"))
readr::write_csv(broom::tidy(modelo_2_log), file.path(carpeta_resultados, "13_modelo_2_coeficientes_log.csv"))
readr::write_csv(broom::tidy(modelo_3_sin_outliers), file.path(carpeta_resultados, "14_modelo_3_coeficientes_log_sin_outliers.csv"))
readr::write_csv(broom::tidy(modelo_4_ponderado), file.path(carpeta_resultados, "15_modelo_4_coeficientes_log_ponderado.csv"))

# Resumen de ajuste de modelos
comparacion_modelos <- dplyr::bind_rows(
  broom::glance(modelo_1) %>% dplyr::mutate(modelo = "M1_original"),
  broom::glance(modelo_2_log) %>% dplyr::mutate(modelo = "M2_log"),
  broom::glance(modelo_3_sin_outliers) %>% dplyr::mutate(modelo = "M3_log_sin_outliers"),
  broom::glance(modelo_4_ponderado) %>% dplyr::mutate(modelo = "M4_log_ponderado")
) %>%
  dplyr::select(modelo, r.squared, adj.r.squared, sigma, statistic, p.value, AIC, BIC, df, df.residual)

readr::write_csv(comparacion_modelos, file.path(carpeta_resultados, "16_comparacion_modelos.csv"))

###############################
# 11. ERRORES ROBUSTOS Y PRUEBAS DE SUPUESTOS
###############################

# Errores estándar robustos para el modelo logarítmico principal
# Corrección definitiva:
# No se usa as.data.frame(coeftest), porque en algunos equipos genera columnas tipo matriz/lista.
# Se calculan manualmente: beta, error robusto HC1, t robusto y p-valor.

vcov_robusta_m2 <- sandwich::vcovHC(modelo_2_log, type = "HC1")

beta_m2 <- stats::coef(modelo_2_log)
se_robusto_m2 <- sqrt(diag(vcov_robusta_m2))

# Alinear errores estándar con los coeficientes, por si R cambia el orden de nombres.
se_robusto_m2 <- se_robusto_m2[names(beta_m2)]

t_robusto_m2 <- beta_m2 / se_robusto_m2

p_robusto_m2 <- 2 * stats::pt(
  q = abs(t_robusto_m2),
  df = stats::df.residual(modelo_2_log),
  lower.tail = FALSE
)

coef_robustos_m2_tabla <- tibble::tibble(
  termino = names(beta_m2),
  estimacion = as.numeric(beta_m2),
  error_robusto = as.numeric(se_robusto_m2),
  estadistico_t = as.numeric(t_robusto_m2),
  p_valor = as.numeric(p_robusto_m2)
)

readr::write_csv(
  coef_robustos_m2_tabla,
  file.path(carpeta_resultados, "17_modelo_2_errores_robustos.csv")
)

# Breusch-Pagan: homocedasticidad
bp_m1 <- lmtest::bptest(modelo_1)
bp_m2 <- lmtest::bptest(modelo_2_log)

bp_resultados <- tibble::tibble(
  modelo = c("M1_original", "M2_log"),
  estadistico_BP = c(unname(bp_m1$statistic), unname(bp_m2$statistic)),
  gl = c(unname(bp_m1$parameter), unname(bp_m2$parameter)),
  p_valor = c(bp_m1$p.value, bp_m2$p.value)
) %>%
  dplyr::mutate(
    decision_5pct = dplyr::if_else(p_valor <= 0.05, "Rechaza homocedasticidad", "No rechaza homocedasticidad")
  )

readr::write_csv(bp_resultados, file.path(carpeta_resultados, "18_breusch_pagan.csv"))

# VIF para multicolinealidad
vif_m2 <- car::vif(modelo_2_log)

if (is.matrix(vif_m2)) {
  vif_tabla <- as.data.frame(vif_m2) %>%
    tibble::rownames_to_column("variable") %>%
    dplyr::mutate(GVIF_ajustado = GVIF^(1 / (2 * Df)))
} else {
  vif_tabla <- tibble::tibble(variable = names(vif_m2), VIF = as.numeric(vif_m2))
}

readr::write_csv(vif_tabla, file.path(carpeta_resultados, "19_vif_modelo_log.csv"))

# Número de condición
X_modelo <- stats::model.matrix(modelo_2_log)
X_modelo <- X_modelo[, colnames(X_modelo) != "(Intercept)", drop = FALSE]
numero_condicion <- kappa(X_modelo, exact = TRUE)

readr::write_csv(
  tibble::tibble(numero_condicion = numero_condicion),
  file.path(carpeta_resultados, "20_numero_condicion_modelo_log.csv")
)

###############################
# 12. GRÁFICOS DE RESIDUOS DEL MODELO LOGARÍTMICO
###############################

datos_residuos <- datos_modelo_log %>%
  dplyr::mutate(
    ajustados_m2 = stats::fitted(modelo_2_log),
    residuos_m2 = stats::resid(modelo_2_log),
    residuos_estandarizados_m2 = stats::rstandard(modelo_2_log),
    cooks_m2 = stats::cooks.distance(modelo_2_log)
  )

readr::write_csv(
  datos_residuos %>% dplyr::select(Identif_upm, Identif_hog, ajustados_m2, residuos_m2, residuos_estandarizados_m2, cooks_m2),
  file.path(carpeta_resultados, "21_residuos_influencia_modelo_log.csv")
)

# Residuos vs ajustados
p_res_aj <- ggplot2::ggplot(datos_residuos, ggplot2::aes(x = ajustados_m2, y = residuos_m2)) +
  ggplot2::geom_point(alpha = 0.25) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
  ggplot2::labs(
    title = "Residuos vs valores ajustados - Modelo logarítmico",
    x = "Valores ajustados",
    y = "Residuos"
  ) +
  ggplot2::theme_minimal()

# Mostrar el gráfico en la pestaña Plots de RStudio
if (isTRUE(mostrar_graficos_en_rstudio)) print(p_res_aj)

ggplot2::ggsave(
  filename = file.path(carpeta_graficos, "residuos_vs_ajustados_modelo_log.png"),
  plot = p_res_aj,
  width = 7,
  height = 5,
  dpi = 300
)

# Q-Q plot de residuos
p_qq_res <- ggplot2::ggplot(datos_residuos, ggplot2::aes(sample = residuos_m2)) +
  ggplot2::stat_qq(alpha = 0.35) +
  ggplot2::stat_qq_line() +
  ggplot2::labs(
    title = "Q-Q plot de residuos - Modelo logarítmico",
    x = "Cuantiles teóricos",
    y = "Cuantiles de residuos"
  ) +
  ggplot2::theme_minimal()

# Mostrar el gráfico en la pestaña Plots de RStudio
if (isTRUE(mostrar_graficos_en_rstudio)) print(p_qq_res)

ggplot2::ggsave(
  filename = file.path(carpeta_graficos, "qqplot_residuos_modelo_log.png"),
  plot = p_qq_res,
  width = 7,
  height = 5,
  dpi = 300
)

# Cook's Distance
p_cook <- ggplot2::ggplot(datos_residuos, ggplot2::aes(x = seq_along(cooks_m2), y = cooks_m2)) +
  ggplot2::geom_col() +
  ggplot2::geom_hline(yintercept = 4 / nrow(datos_residuos), linetype = "dashed") +
  ggplot2::labs(
    title = "Distancia de Cook - Modelo logarítmico",
    x = "Observación",
    y = "Cook's Distance"
  ) +
  ggplot2::theme_minimal()

# Mostrar el gráfico en la pestaña Plots de RStudio
if (isTRUE(mostrar_graficos_en_rstudio)) print(p_cook)

ggplot2::ggsave(
  filename = file.path(carpeta_graficos, "cooks_distance_modelo_log.png"),
  plot = p_cook,
  width = 8,
  height = 5,
  dpi = 300
)

###############################
# 13. ANÁLISIS DE SENSIBILIDAD ADICIONAL
###############################

# Sensibilidad con variable alternativa d1:
# Alimentos y bebidas no alcohólicas.

datos_modelo_log <- datos_modelo_log %>%
  dplyr::mutate(log_gasto_alimentos_bebidas = dplyr::if_else(gasto_alimentos_bebidas >= 0, log1p(gasto_alimentos_bebidas), NA_real_))

modelo_sensibilidad_d1 <- stats::lm(
  log_gasto_alimentos_bebidas ~ log_ingreso + tam_hogar + edu_jefe + area + tarjeta_credito + region,
  data = datos_modelo_log
)

readr::write_csv(
  broom::tidy(modelo_sensibilidad_d1),
  file.path(carpeta_resultados, "22_modelo_sensibilidad_d1_alimentos_bebidas.csv")
)

# Box-Cox para evaluar transformación de la variable dependiente.
# Se usa el modelo original con gasto positivo.

base_boxcox <- datos_modelo %>% dplyr::filter(gasto_alimentos > 0, ingreso_total >= 0)
modelo_boxcox_base <- stats::lm(
  gasto_alimentos ~ ingreso_total + tam_hogar + edu_jefe + area + tarjeta_credito + region,
  data = base_boxcox
)

# Mostrar Box-Cox en la pestaña Plots de RStudio
if (isTRUE(mostrar_graficos_en_rstudio)) {
  MASS::boxcox(modelo_boxcox_base, lambda = seq(-2, 2, by = 0.1))
}

# Guardar Box-Cox como imagen PNG
png(file.path(carpeta_graficos, "boxcox_modelo_original.png"), width = 900, height = 700)
MASS::boxcox(modelo_boxcox_base, lambda = seq(-2, 2, by = 0.1))
dev.off()

###############################
# 14. GUÍA DE INTERPRETACIÓN AUTOMÁTICA
###############################

# Esta tabla sirve como apoyo para redactar el informe.
# La interpretación final debe revisarse con los signos y p-valores obtenidos.

guia_interpretacion <- tibble::tibble(
  variable = c(
    "log_ingreso",
    "tam_hogar",
    "edu_jefe",
    "areaRural",
    "tarjeta_creditoSi",
    "regionSierra / regionAmazonia / regionInsular"
  ),
  lectura = c(
    "En el modelo log-log, el coeficiente se interpreta como elasticidad aproximada: variación porcentual del gasto en alimentos ante un cambio de 1% en el ingreso.",
    "Cambio esperado en el logaritmo del gasto alimentario ante un miembro adicional en el hogar, manteniendo constantes las demás variables.",
    "Diferencia esperada respecto al nivel educativo de referencia del jefe/a de hogar.",
    "Diferencia esperada del área rural respecto al área urbana, controlando por ingreso, tamaño, educación, tarjeta y región.",
    "Diferencia esperada entre hogares con tarjeta de crédito y hogares sin tarjeta de crédito.",
    "Diferencias regionales respecto a la región de referencia, controlando por las demás variables."
  )
)

readr::write_csv(guia_interpretacion, file.path(carpeta_resultados, "23_guia_interpretacion_coeficientes.csv"))

###############################
# 15. MOSTRAR RESULTADOS EN CONSOLA Y/O VIEWER DE RSTUDIO
###############################

# Esta sección permite ver los resultados directamente en la consola de RStudio,
# además de guardarlos en archivos dentro de resultados_G3.
# Si no quieres verlos impresos, cambia mostrar_resultados_en_consola <- FALSE.

if (isTRUE(mostrar_resultados_en_consola)) {
  
  mostrar_titulo("RUTA DE ARCHIVOS GENERADOS")
  cat("Carpeta de resultados:", carpeta_resultados, "\n")
  cat("Carpeta de gráficos:", carpeta_graficos, "\n")
  
  mostrar_tabla(resumen_na, "01. Diagnóstico de valores perdidos", n = 30)
  mostrar_tabla(as_tibble(mcar_resultado), "02. Prueba MCAR de Little", n = 30)
  mostrar_tabla(tratamiento_na, "03. Tratamiento de valores perdidos", n = 10)
  
  mostrar_tabla(descriptivos_ponderados, "04. Estadísticos descriptivos ponderados", n = 20)
  mostrar_tabla(frecuencias_ponderadas, "05. Frecuencias ponderadas categóricas", n = 40)
  
  mostrar_tabla(outliers_tukey, "06. Outliers univariantes por criterio de Tukey", n = 20)
  mostrar_tabla(resumen_mahal, "07. Resumen de outliers multivariantes por Mahalanobis", n = 10)
  
  mostrar_tabla(shapiro_resultados, "08. Normalidad marginal: Shapiro-Wilk", n = 20)
  mostrar_tabla(mardia_resultado, "09. Normalidad multivariante: test de Mardia manual", n = 20)
  
  mostrar_titulo("10. Matriz de correlaciones")
  print(round(matriz_cor, 3))
  
  mostrar_titulo("11. Modelo 1: regresión lineal múltiple sin transformación")
  print(summary(modelo_1))
  
  mostrar_titulo("12. Modelo 2: regresión lineal múltiple logarítmica")
  print(summary(modelo_2_log))
  
  mostrar_titulo("13. Modelo 3: modelo logarítmico sin outliers multivariantes")
  print(summary(modelo_3_sin_outliers))
  
  mostrar_titulo("14. Modelo 4: modelo logarítmico ponderado con Fexp")
  print(summary(modelo_4_ponderado))
  
  mostrar_tabla(comparacion_modelos, "15. Comparación de modelos", n = 10)
  mostrar_tabla(coef_robustos_m2_tabla, "16. Coeficientes del modelo logarítmico con errores robustos HC1", n = 40)
  mostrar_tabla(bp_resultados, "17. Prueba de Breusch-Pagan", n = 10)
  mostrar_tabla(vif_tabla, "18. Multicolinealidad: VIF / GVIF ajustado", n = 30)
  
  mostrar_titulo("19. Número de condición")
  print(numero_condicion)
  
  mostrar_tabla(
    datos_residuos %>% dplyr::select(Identif_upm, Identif_hog, ajustados_m2, residuos_m2, residuos_estandarizados_m2, cooks_m2),
    "20. Primeras observaciones de residuos e influencia",
    n = 20
  )
  
  mostrar_titulo("21. Análisis de sensibilidad con d1: alimentos y bebidas no alcohólicas")
  print(summary(modelo_sensibilidad_d1))
  mostrar_tabla(broom::tidy(modelo_sensibilidad_d1), "22. Coeficientes del modelo de sensibilidad d1", n = 40)
  
  mostrar_tabla(guia_interpretacion, "23. Guía de interpretación de coeficientes", n = 20)
  
  mostrar_titulo("LECTURA RÁPIDA PARA EL INFORME")
  cat("- Revise el p-valor global del modelo logarítmico en el resumen de Modelo 2.\n")
  cat("- Para cada variable, use la tabla de errores robustos HC1 para decidir significancia.\n")
  cat("- Si Breusch-Pagan tiene p <= 0.05, reporte heterocedasticidad y use errores robustos.\n")
  cat("- Si los VIF/GVIF ajustados son bajos, indique que no hay multicolinealidad severa.\n")
  cat("- Compare Modelo 2 y Modelo 3 para el análisis de sensibilidad sin outliers.\n")
}

# Opcional: abrir tablas en el visor de datos de RStudio.
# Se recomienda usarlo solo si se quiere revisar manualmente las tablas.
if (isTRUE(abrir_tablas_en_rstudio) && interactive()) {
  View(descriptivos_ponderados, title = "Descriptivos ponderados")
  View(frecuencias_ponderadas, title = "Frecuencias ponderadas")
  View(outliers_tukey, title = "Outliers Tukey")
  View(resumen_mahal, title = "Resumen Mahalanobis")
  View(shapiro_resultados, title = "Shapiro-Wilk")
  View(mardia_resultado, title = "Mardia")
  View(comparacion_modelos, title = "Comparación de modelos")
  View(coef_robustos_m2_tabla, title = "Errores robustos Modelo 2")
  View(bp_resultados, title = "Breusch-Pagan")
  View(vif_tabla, title = "VIF Modelo 2")
}

###############################
# 16. GUARDAR OBJETOS FINALES
###############################

saveRDS(datos_modelo, file.path(carpeta_resultados, "datos_modelo_final.rds"))
saveRDS(datos_modelo_log, file.path(carpeta_resultados, "datos_modelo_log_final.rds"))
saveRDS(modelo_1, file.path(carpeta_resultados, "modelo_1_original.rds"))
saveRDS(modelo_2_log, file.path(carpeta_resultados, "modelo_2_log.rds"))
saveRDS(modelo_3_sin_outliers, file.path(carpeta_resultados, "modelo_3_log_sin_outliers.rds"))
saveRDS(modelo_4_ponderado, file.path(carpeta_resultados, "modelo_4_log_ponderado.rds"))

cat("\n=======================================================\n")
cat("SCRIPT FINALIZADO CORRECTAMENTE\n")
cat("Revisa la carpeta:", carpeta_resultados, "\n")
cat("Principales archivos generados:\n")
cat("- 04_descriptivos_ponderados_numericos.csv\n")
cat("- 06_outliers_univariantes_tukey.csv\n")
cat("- 08_resumen_mahalanobis.csv\n")
cat("- 09_normalidad_marginal_shapiro.csv\n")
cat("- 10_normalidad_multivariante_mardia.csv\n")
cat("- 13_modelo_2_coeficientes_log.csv\n")
cat("- 17_modelo_2_errores_robustos.csv\n")
cat("- 19_vif_modelo_log.csv\n")
cat("- 20_numero_condicion_modelo_log.csv\n")
cat("Los gráficos también se muestran en la pestaña Plots si mostrar_graficos_en_rstudio = TRUE.\n")
cat("============================================