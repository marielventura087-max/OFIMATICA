# ============================================================
# EVALUACIÓN FINAL - MÓDULO IV R.STUDIO
# Informalidad laboral y pobreza en el Perú: 2025
# Curso: Ofimática 2026-II - UNCP
# Instructor: Mirko Smith Caja Ventura
# Integrantes del equipo: - Aliaga Ortiz Kener Saul
#                         - Ramos Contreras Katherine Dayana
#                         - Ventura Escobar Denith Mariel
#
# ============================================================
#
# PROBLEMA
#   ¿Quiénes concentran la informalidad laboral en el Perú y cómo se
#   relaciona con el ingreso, la educación, la zona y la pobreza del hogar?

# Tabla de contenido
#   0. Preparación
#   1. Base de trabajo
#   2. Análisis univariado
#   3. Análisis bivariado
#   4. Segmento prioritario
#   5. Informalidad y pobreza
#   6. Conclusiones
#============================================================








# 0.    Preparación 

rm(list = ls())

paquetes <- c("haven", "dplyr", "ggplot2", "scales", "stringi",
              "moments", "sf", "geodata", "ggrepel", "patchwork")

nuevos <- paquetes[!paquetes %in% rownames(installed.packages())]

if (length(nuevos) > 0) {
  install.packages(nuevos, dependencies = TRUE)
}

library(haven)
library(dplyr)
library(ggplot2)
library(scales)
library(sf)
library(ggrepel)
library(patchwork)

# Carpeta de trabajo de tu laptop
ruta_proyecto <- "C:/Users/ADMIN/OneDrive/Documentos/OFIMATICA/MODULO_4/FINAL"

if (dir.exists(ruta_proyecto)) {
  setwd(ruta_proyecto)
} else {
  message("No existe la ruta indicada; se usa la carpeta actual: ", getwd())
  ruta_proyecto <- getwd()
}

# Verificar que existan los archivos .dta
if (!file.exists("sumaria-2025-12g.dta") ||
    !file.exists("enaho01a-2025-500.dta")) {
  stop("No encuentro los archivos .dta en la ruta indicada: ",
       ruta_proyecto, call. = FALSE)
}

# Verificar carpeta de trabajo
getwd()

# Crear carpetas para guardar resultados
dir.create("tablas", showWarnings = FALSE)
dir.create("mapa_peru", showWarnings = FALSE)
dir.create("graficos", showWarnings = FALSE)

# Carpetas de salida con ruta completa (los gráficos se guardan solos aquí)
carpeta_graficos <- file.path(ruta_proyecto, "graficos")
carpeta_mapas    <- file.path(ruta_proyecto, "mapa_peru")

# Archivos de entrada
f500 <- "enaho01a-2025-500.dta"
fsum <- "sumaria-2025-12g.dta"

USAR_RDS <- TRUE


# Funciones 


leer_dta <- function(archivo, cols) {
  nombres <- names(read_dta(archivo, n_max = 1))
  usar <- nombres[tolower(nombres) %in% tolower(cols)]
  d <- read_dta(archivo, col_select = all_of(usar))
  names(d) <- tolower(names(d))
  claves <- intersect(c("conglome", "vivienda", "hogar", "codperso"), names(d))
  d %>% mutate(across(all_of(claves), ~ trimws(as.character(.x))))
}

normaliza <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  toupper(trimws(gsub("\\s+", " ", x)))
}
#                DADO Q EL MODULO 500 NO TIENE OCUPINF
#                 PODEMOS ENCONTRARLA INDIRECTAMENTE
# Arma la informalidad cuando el módulo 500 no trae 'ocupinf'.
# Sigue la definición INEI/OIT con preguntas del mismo módulo:
#   - familiar no remunerado ........ informal
#   - empleador o independiente ..... informal si el negocio no tiene RUC
#   - empleado, obrero, del hogar ... informal si no tiene RUC o no tiene
#                                     seguro de salud del trabajo (si esa
#                                     pregunta no existe, se usa "sin contrato")
# Los códigos se sacan de las etiquetas del .dta.
# Resultado: 1 = informal, 2 = formal (igual que 'ocupinf')

construir_ocupinf <- function(d) {
  num <- function(x) as.numeric(zap_labels(x))
  
  # código que corresponde a una etiqueta (si no la encuentra, usa 'defecto')
  codigo <- function(x, patron, defecto) {
    et <- attr(x, "labels")
    r <- if (is.null(et)) numeric(0) else
      as.numeric(et[grepl(patron, normaliza(names(et)))])
    if (length(r) == 0) defecto else r
  }
  
  # TRUE si la respuesta es "Sí" (unas preguntas van 1/2 y otras son casilla)
  es_si <- function(x) {
    v <- num(x)
    et <- attr(x, "labels")
    if (!is.null(et) && any(grepl("^NO\\b", normaliza(names(et))))) {
      v %in% codigo(x, "^SI\\b", 1)
    } else {
      !is.na(v) & v > 0
    }
  }
  
  p507   <- num(d$p507)
  p510a1 <- num(d$p510a1)
  
  c_tfnr <- codigo(d$p507, "FAMILIAR NO REMUNERADO", 5)
  c_inde <- c(codigo(d$p507, "EMPLEADOR|PATRON", 1),
              codigo(d$p507, "INDEPENDIENTE", 2))
  c_depe <- c(codigo(d$p507, "^EMPLEADO\\b", 3),   # ^ y \\b para no tomar "Empleador"
              codigo(d$p507, "OBRERO", 4),
              codigo(d$p507, "HOGAR", 6))
  sin_ruc <- p510a1 %in% codigo(d$p510a1, "NO ESTA REGISTRADO|NO TIENE RUC|SIN RUC", 3)
  
  # ¿hay una pregunta de seguro de salud en el trabajo?
  cand <- intersect(paste0("p511", 1:12), names(d))
  etiq <- vapply(cand, function(v) {
    normaliza(paste(attr(d[[v]], "label"), collapse = " "))
  }, character(1))
  v_seg <- cand[grepl("SEGURO", etiq) & grepl("SALUD", etiq)]
  
  if (length(v_seg) > 0) {
    tiene_seg <- es_si(d[[v_seg[1]]])
    regla <- paste0("sin RUC o sin seguro de salud (", v_seg[1], ")")
  } else {
    sin_cont <- num(d$p511a) %in% codigo(d$p511a, "SIN CONTRATO|LOCACION", c(6, 7))
    regla <- "sin RUC o sin contrato (p511a)"
  }
  
  inf <- rep(NA, length(p507))
  inf[p507 %in% c_tfnr] <- TRUE
  
  i_ind <- p507 %in% c_inde
  inf[i_ind] <- ifelse(is.na(p510a1[i_ind]), NA, sin_ruc[i_ind])
  
  i_dep <- p507 %in% c_depe
  if (length(v_seg) > 0) {
    inf[i_dep] <- sin_ruc[i_dep] | !tiene_seg[i_dep]
  } else {
    inf[i_dep] <- sin_ruc[i_dep] | sin_cont[i_dep]
  }
  
  cat("Informalidad construida con p507, p510a1 y:", regla, "\n")
  ifelse(is.na(inf), NA_real_, ifelse(inf, 1, 2))
}

# Mediana ponderada
mediana_pond <- function(x, w) {
  ok <- is.finite(x) & is.finite(w)
  x <- x[ok]
  w <- w[ok]
  if (length(x) == 0) return(NA_real_)
  o <- order(x)
  x <- x[o]
  w <- w[o]
  x[which(cumsum(w) >= sum(w) / 2)[1]]
}

# Estadísticos descriptivos 
estadisticos <- function(x) {
  x <- x[is.finite(x)]
  data.frame(
    Promedio  = mean(x),
    Mediana   = median(x),
    Sd        = sd(x),
    CV        = sd(x) * 100 / mean(x),
    Asimetria = moments::skewness(x),
    Kurtosis  = moments::kurtosis(x)
  )
}

# Tasa de informalidad ponderada por uno o más grupos
tabla_inf <- function(df, ...) {
  df %>%
    group_by(...) %>%
    summarise(
      n_muestra     = n(),
      ocupados      = sum(fac500a),
      informales    = sum(fac500a[condicion == "Informal"]),
      tasa_informal = 100 * informales / ocupados,
      .groups = "drop"
    )
}

# Estilo de los gráficos ------------------------------------------
# Paleta: rojo carmín = informal (alerta) | azul pizarra = formal
col_inf  <- "#B5262B"
col_for  <- "#2C4A63"
col_txt  <- "#1F2933"
col_gris <- "#6B7785"

# Escala de alerta (amarillo -> rojo oscuro) y escala de pobreza
cols_alerta <- c("#FFF1C9", "#F8B46B", "#E0592A", "#A61C1C", "#5C0A0A")
cols_pobreza <- c("Pobre extremo" = "#7A1411", "Pobre no extremo" = "#E0592A",
                  "No pobre" = "#C5CFD8")

fuente <- "Fuente: Elaboración propia en RStudio con datos del INEI - ENAHO 2025 (factor de expansión fac500a)"

pct <- function(x) paste0(x, "%")

tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 16, color = col_txt),
        plot.subtitle = element_text(size = 11.5, color = col_gris, margin = margin(b = 10)),
        plot.caption = element_text(color = col_gris, size = 9, hjust = 0, margin = margin(t = 10)),
        plot.title.position = "plot", plot.caption.position = "plot",
        axis.title = element_text(size = 11, color = col_gris),
        axis.text = element_text(color = col_txt),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "grey90", linewidth = 0.4),
        plot.margin = margin(14, 18, 10, 14),
        plot.background = element_rect(fill = "white", color = NA),
        legend.position = "bottom")

# Guarda cada gráfico en alta resolución (300 dpi) en la carpeta graficos/
guardar <- function(g, nombre, ancho = 10, alto = 6.5) {
  ruta <- file.path(carpeta_graficos, paste0(nombre, ".png"))
  ggsave(ruta, g, width = ancho, height = alto, dpi = 300, bg = "white")
  cat("Gráfico guardado en:", ruta, "\n")
}



















#                                 1. Base de trabajo 

ruta_rds <- file.path("tablas", "base_trabajo.rds")

# Si el RDS guardado es antiguo (sin ubigeo), se reconstruye la base
if (USAR_RDS && file.exists(ruta_rds) && "cod_ubigeo" %in% names(readRDS(ruta_rds))) {
  
  base <- readRDS(ruta_rds)
  cat("Base cargada desde", ruta_rds, "\n")
  
} else {
  
  claves_p <- c("conglome", "vivienda", "hogar", "codperso")
  claves_h <- c("conglome", "vivienda", "hogar")
  
  # 1.1 Módulo 500 ----------------------------------------------
  cols500 <- c(claves_p, "ubigeo", "estrato", "ocu500", "ocupinf", "fac500a",
               "p207", "p208a", "p301a", "i524a1", "i530a", "i538a1", "i541a",
               "p507", "p510a1", "p511a", paste0("p511", 1:12))
  
  d500 <- leer_dta(f500, cols500)
  
  necesarias <- c("ubigeo", "estrato", "ocu500", "fac500a", "p207", "p208a", "p301a")
  if (!"ocupinf" %in% names(d500)) necesarias <- c(necesarias, "p507", "p510a1")
  faltan <- setdiff(necesarias, names(d500))
  if (length(faltan) > 0) {
    stop("El módulo 500 no trae: ", paste(faltan, collapse = ", "), call. = FALSE)
  }
  
  if (!"ocupinf" %in% names(d500)) {
    d500$ocupinf <- construir_ocupinf(d500)
    print(table(d500$ocupinf[d500$ocu500 == 1], useNA = "ifany"))
  }
  
  # 1.2 Sumaria: pobreza del hogar --------------------------------
  dsum <- leer_dta(fsum, c(claves_h, "pobreza")) %>%
    distinct(across(all_of(claves_h)), .keep_all = TRUE)
  if (!"pobreza" %in% names(dsum)) stop("La sumaria no trae 'pobreza'.", call. = FALSE)
  
  # 1.3 Variables del análisis --------------------------------------
  cols_ing <- intersect(c("i524a1", "i530a", "i538a1", "i541a"), names(d500))
  
  base <- d500 %>%
    mutate(across(c(ocu500, ocupinf, p207, p208a, p301a, estrato, fac500a,
                    all_of(cols_ing)),
                  ~ as.numeric(zap_labels(.x)))) %>%
    filter(ocu500 == 1, ocupinf %in% c(1, 2), !is.na(fac500a), fac500a > 0) %>%
    left_join(dsum, by = claves_h)
  
  # Ingreso laboral mensual aproximado (S/): suma de los ingresos anuales
  # (principal y secundario, dependiente e independiente) entre 12
  m_ing <- as.matrix(base[, cols_ing])
  ingreso <- rowSums(m_ing, na.rm = TRUE) / 12
  ingreso[rowSums(!is.na(m_ing)) == 0 | ingreso <= 0] <- NA
  base$ingreso_mes <- ingreso
  
  nombres_dep <- c(
    "01" = "Amazonas", "02" = "Áncash", "03" = "Apurímac", "04" = "Arequipa",
    "05" = "Ayacucho", "06" = "Cajamarca", "07" = "Callao", "08" = "Cusco",
    "09" = "Huancavelica", "10" = "Huánuco", "11" = "Ica", "12" = "Junín",
    "13" = "La Libertad", "14" = "Lambayeque", "15" = "Lima", "16" = "Loreto",
    "17" = "Madre de Dios", "18" = "Moquegua", "19" = "Pasco", "20" = "Piura",
    "21" = "Puno", "22" = "San Martín", "23" = "Tacna", "24" = "Tumbes",
    "25" = "Ucayali"
  )
  
  base <- base %>%
    mutate(
      cod_dep = substr(sprintf("%06d", suppressWarnings(as.integer(ubigeo))), 1, 2),
      cod_ubigeo = sprintf("%06d", suppressWarnings(as.integer(ubigeo))),
      depto = unname(nombres_dep[cod_dep]),
      area = if_else(estrato <= 5, "Urbana", "Rural"),
      sexo = factor(p207, levels = c(1, 2), labels = c("Hombre", "Mujer")),
      grupo_edad = cut(p208a, breaks = c(13, 24, 39, 59, Inf),
                       labels = c("14-24", "25-39", "40-59", "60+")),
      educ = case_when(
        p301a %in% 1:4 ~ "Primaria o menos",
        p301a == 5 ~ "Secundaria incompleta",
        p301a == 6 ~ "Secundaria completa",
        p301a %in% 7:8 ~ "Superior no universitaria",
        p301a %in% 9:11 ~ "Superior universitaria o posgrado",
        TRUE ~ NA_character_
      ),
      educ = factor(educ, levels = c("Primaria o menos", "Secundaria incompleta",
                                     "Secundaria completa",
                                     "Superior no universitaria",
                                     "Superior universitaria o posgrado")),
      condicion = factor(ocupinf, levels = c(1, 2), labels = c("Informal", "Formal")),
      pobre_cat = factor(as.numeric(zap_labels(pobreza)), levels = c(1, 2, 3),
                         labels = c("Pobre extremo", "Pobre no extremo", "No pobre")),
      pobre = case_when(is.na(pobre_cat) ~ NA_integer_,
                        pobre_cat == "No pobre" ~ 0L,
                        TRUE ~ 1L)
    ) %>%
    select(conglome, vivienda, hogar, codperso, depto, cod_ubigeo, area, sexo,
           grupo_edad, educ, condicion, ingreso_mes, pobre_cat, pobre, fac500a)
  
  saveRDS(base, ruta_rds)
}

# Revisión de la base
glimpse(base)
colSums(is.na(base))

cat("\nOcupados (muestra):", nrow(base),
    "\nOcupados (población expandida):", comma(sum(base$fac500a)), "\n")






















#                            2. Análisis univariado 

# 2.1 Condición de informalidad (Gráfico 1) ---------------------------------
res_condicion <- base %>%
  group_by(condicion) %>%
  summarise(ocupados = sum(fac500a), .groups = "drop") %>%
  mutate(porcentaje = 100 * ocupados / sum(ocupados))

print(res_condicion)
write.csv(res_condicion, "tablas/01_condicion_informalidad.csv", row.names = FALSE)

tasa_nac <- res_condicion$porcentaje[res_condicion$condicion == "Informal"]

g1 <- ggplot(res_condicion, aes(x = condicion, y = porcentaje, fill = condicion)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.1f%%", porcentaje)),
            vjust = -0.5, size = 7, fontface = "bold", color = col_txt) +
  geom_text(aes(label = paste0(round(ocupados / 1e6, 1), " millones\nde ocupados")),
            vjust = 1.4, size = 4.3, color = "white", lineheight = 0.95) +
  scale_fill_manual(values = c("Informal" = col_inf, "Formal" = col_for)) +
  scale_y_continuous(labels = pct, limits = c(0, 100), breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(title = paste0(round(tasa_nac / 10), " de cada 10 ocupados trabaja en la informalidad"),
       subtitle = "Condición de informalidad de los ocupados, Perú 2025",
       x = NULL, y = "Porcentaje de ocupados", caption = fuente) +
  tema +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 13, face = "bold"))
print(g1)
guardar(g1, "g1_condicion_informalidad", 8, 6.5)
















# 2.2 Ingreso laboral mensual (Gráfico 2) -----------------------------------
print(estadisticos(base$ingreso_mes))

# Para graficar se excluye el 1% más bajo y el 1% más alto (valores extremos)
ing <- base %>% filter(!is.na(ingreso_mes), ingreso_mes > 0)
lim <- quantile(ing$ingreso_mes, c(0.01, 0.99))
ing <- ing %>%
  filter(between(ingreso_mes, lim[1], lim[2])) %>%
  mutate(w = fac500a / sum(fac500a))

med_ing <- mediana_pond(ing$ingreso_mes, ing$fac500a)
prom_ing <- weighted.mean(ing$ingreso_mes, ing$fac500a)
bw_ing <- bw.nrd0(log10(ing$ingreso_mes))   # suavizado de la curva (evita avisos con pesos)

g2 <- ggplot(ing, aes(x = ingreso_mes)) +
  geom_histogram(aes(y = after_stat(density), weight = w), bins = 40,
                 fill = col_inf, alpha = 0.85, color = "white", linewidth = 0.2) +
  geom_density(aes(weight = w), bw = bw_ing, color = col_txt, linewidth = 1) +
  geom_vline(xintercept = med_ing, linetype = "dashed", color = col_for, linewidth = 0.9) +
  geom_vline(xintercept = prom_ing, linetype = "dashed", color = col_txt, linewidth = 0.9) +
  annotate("text", x = med_ing, y = Inf, hjust = 1.08, vjust = 2, fontface = "bold",
           color = col_for, size = 4.2,
           label = paste0("Mediana\nS/ ", comma(round(med_ing)))) +
  annotate("text", x = prom_ing, y = Inf, hjust = -0.08, vjust = 2, fontface = "bold",
           color = col_txt, size = 4.2,
           label = paste0("Promedio\nS/ ", comma(round(prom_ing)))) +
  scale_x_log10(breaks = c(100, 300, 1000, 3000, 10000),
                labels = label_comma(prefix = "S/ ")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.28))) +
  labs(title = "Distribución del ingreso laboral mensual de los ocupados",
       subtitle = "Análisis univariado: la mayoría gana poco y el promedio supera a la mediana",
       x = "Ingreso laboral mensual (S/, escala logarítmica)", y = "Densidad",
       caption = paste0(fuente, ". Se excluye el 1% más bajo y el 1% más alto.")) +
  tema +
  theme(panel.grid.major.y = element_blank())
print(g2)
guardar(g2, "g2_ingreso_laboral")





















#                         3. Análisis bivariado 

# 3.1 Informalidad y nivel educativo (Gráfico 3) ----------------------------
inf_educ <- base %>% filter(!is.na(educ)) %>% tabla_inf(educ)
print(inf_educ)
write.csv(inf_educ, "tablas/02_informalidad_educacion.csv", row.names = FALSE)

g3 <- ggplot(inf_educ, aes(x = tasa_informal, y = educ, fill = tasa_informal)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_vline(xintercept = tasa_nac, color = "white", linewidth = 1.8) +
  geom_vline(xintercept = tasa_nac, linetype = "dashed", color = col_txt, linewidth = 0.8) +
  geom_text(aes(x = 1.5, label = sprintf("%.1f%%", tasa_informal)),
            hjust = 0, size = 5.2, fontface = "bold", color = "white") +
  annotate("text", x = tasa_nac, y = Inf, hjust = -0.05, vjust = 1.3, size = 4,
           color = col_txt, fontface = "italic",
           label = paste0("Promedio nacional: ", round(tasa_nac, 1), "%")) +
  scale_fill_gradient(low = "#D9722A", high = "#5C0A0A") +
  scale_x_continuous(limits = c(0, 105), breaks = seq(0, 100, 25), labels = pct,
                     expand = expansion(mult = c(0, 0))) +
  scale_y_discrete(limits = rev, labels = label_wrap(28),
                   expand = expansion(add = c(0.6, 0.9))) +
  labs(title = "La informalidad baja a medida que sube el nivel educativo",
       subtitle = "Tasa de informalidad (% de ocupados informales) según nivel educativo, Perú 2025",
       x = "% de ocupados informales", y = NULL, caption = fuente) +
  tema +
  theme(panel.grid.major.y = element_blank())
print(g3)
guardar(g3, "g3_informalidad_educacion")








# 3.2 Informalidad por departamento (tabla y PANEL DE MAPAS) ----------------
inf_dep <- base %>%
  filter(!is.na(depto)) %>%
  tabla_inf(depto) %>%
  arrange(desc(tasa_informal))
print(inf_dep, n = 25)
write.csv(inf_dep, "tablas/06_informalidad_departamento.csv", row.names = FALSE)

# Departamento más informal
dep_top <- inf_dep$depto[1]

# Tasa de informalidad por provincia dentro de ese departamento
# (la provincia se identifica con los 4 primeros dígitos del ubigeo)
inf_prov <- base %>%
  filter(depto == dep_top) %>%
  mutate(cod_prov = substr(cod_ubigeo, 1, 4)) %>%
  tabla_inf(cod_prov) %>%
  filter(n_muestra >= 30) %>%
  arrange(desc(tasa_informal))
print(inf_prov)
write.csv(inf_prov, "tablas/06b_informalidad_provincia.csv", row.names = FALSE)

# El mapa se descarga una vez y queda guardado en mapa_peru/.
# Si no hay internet ni archivo guardado, el mapa se salta.
mapa_peru <- tryCatch({
  suppressMessages(sf_use_s2(FALSE))
  geodata::gadm(country = "PER", level = 1, path = "mapa_peru") %>%
    st_as_sf() %>%
    mutate(llave = normaliza(NAME_1),
           llave = if_else(llave %in% c("LIMA PROVINCE", "LIMA PROVINCIA"),
                           "LIMA", llave)) %>%
    group_by(llave) %>%
    summarise()   # une Lima provincia con Lima región en un solo polígono
}, error = function(e) {
  cat("No se pudo obtener el mapa:", conditionMessage(e), "\n")
  NULL
})

# Tema común de los mapas
tema_mapa <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13, color = col_txt),
        plot.subtitle = element_text(size = 10, color = col_gris, margin = margin(b = 6)),
        plot.margin = margin(8, 8, 8, 8),
        legend.position = "bottom",
        legend.title = element_text(size = 9, color = col_gris),
        legend.text = element_text(size = 8),
        legend.key.width = unit(2, "cm"),
        legend.key.height = unit(0.3, "cm"))

# Mapa coloreado por tasa de informalidad (sirve para departamentos y provincias)
# datos: sf con columnas 'nombre' y 'tasa_informal'; resaltar: TRUE/FALSE por fila
mapa_tasa <- function(datos, resaltar, titulo, subtitulo, tam = 2.5) {
  cen <- suppressWarnings(st_point_on_surface(datos))
  datos$lon <- st_coordinates(cen)[, 1]
  datos$lat <- st_coordinates(cen)[, 2]
  datos$etiqueta <- ifelse(is.na(datos$tasa_informal), "",
                           paste0(datos$nombre, "\n", round(datos$tasa_informal, 1), "%"))
  ggplot(datos) +
    geom_sf(aes(fill = tasa_informal), color = "white", linewidth = 0.3) +
    geom_sf(data = datos[resaltar, ], fill = NA, color = "black", linewidth = 1.1) +
    geom_text_repel(data = st_drop_geometry(datos),
                    aes(x = lon, y = lat, label = etiqueta),
                    size = tam, lineheight = 0.9, bg.color = "white", bg.r = 0.12,
                    segment.color = "grey35", segment.size = 0.25,
                    min.segment.length = 0.1, max.overlaps = Inf, seed = 10) +
    scale_fill_gradientn(colors = cols_alerta, na.value = "grey90", labels = pct,
                         guide = guide_colorbar(title.position = "top", title.hjust = 0.5)) +
    labs(title = titulo, subtitle = subtitulo, fill = "% de ocupados informales") +
    tema_mapa
}

g6 <- NULL   # mapa general
g7 <- NULL   # mapa del departamento más informal

if (!is.null(mapa_peru)) {
  
  # --- Mapa A: Perú por departamento ---
  inf_dep_llave <- inf_dep %>% mutate(llave = normaliza(depto))
  sin_match <- setdiff(inf_dep_llave$llave, mapa_peru$llave)
  if (length(sin_match) > 0) {
    warning("Departamentos sin correspondencia en el mapa: ", paste(sin_match, collapse = ", "))
  }
  mapa_inf <- left_join(mapa_peru, inf_dep_llave, by = "llave") %>% mutate(nombre = depto)
  
  g6 <- mapa_tasa(mapa_inf, mapa_inf$nombre %in% dep_top,
                  "Informalidad laboral por departamento",
                  paste0("Perú, 2025 (promedio nacional: ", round(tasa_nac, 1), "%)"))
  
  # --- Mapa B: provincias del departamento más informal ---
  mapa_prov <- tryCatch({
    geodata::gadm(country = "PER", level = 2, path = "mapa_peru") %>%
      st_as_sf() %>%
      filter(normaliza(NAME_1) == normaliza(dep_top)) %>%
      mutate(cod_prov = CC_2)
  }, error = function(e) {
    cat("No se pudo obtener el mapa provincial:", conditionMessage(e), "\n")
    NULL
  })
  
  if (!is.null(mapa_prov) && nrow(inf_prov) > 0 &&
      any(mapa_prov$cod_prov %in% inf_prov$cod_prov)) {
    top_prov <- inf_prov[1, ]
    mapa_prov <- left_join(mapa_prov, inf_prov, by = "cod_prov") %>% mutate(nombre = NAME_2)
    nom_top <- mapa_prov$NAME_2[mapa_prov$cod_prov == top_prov$cod_prov][1]
    
    g7 <- mapa_tasa(mapa_prov, mapa_prov$cod_prov %in% top_prov$cod_prov,
                    paste0(dep_top, ": ", nom_top, " es la provincia más informal"),
                    paste0("Tasa de ", round(top_prov$tasa_informal, 1),
                           "% (provincias con 30+ casos en la muestra)"), tam = 2.7)
  } else {
    cat("No se cruzaron las provincias con el mapa (revisar códigos CC_2).\n")
  }
}

# --- Ranking: 3 departamentos más informales ---
top3 <- inf_dep %>%
  slice_head(n = 3) %>%
  mutate(depto = paste0(row_number(), ". ", depto),
         depto = factor(depto, levels = rev(depto)))

g_rank <- ggplot(top3, aes(x = tasa_informal, y = depto, fill = tasa_informal)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.1f%%", tasa_informal)),
            hjust = -0.15, size = 5, fontface = "bold", color = col_txt) +
  geom_vline(xintercept = tasa_nac, color = "white", linewidth = 1.8) +
  geom_vline(xintercept = tasa_nac, linetype = "dashed", color = col_txt, linewidth = 0.8) +
  scale_fill_gradient(low = "#E0592A", high = "#5C0A0A") +
  scale_x_continuous(limits = c(0, 110), breaks = seq(0, 100, 25), labels = pct,
                     expand = expansion(mult = c(0, 0))) +
  labs(title = "Top 3 departamentos más informales",
       subtitle = "Línea punteada: promedio nacional",
       x = "% de ocupados informales", y = NULL) +
  tema +
  theme(panel.grid.major.y = element_blank(), plot.margin = margin(8, 8, 8, 8))

# --- Gráfico 4: panel final (mapas + ranking) ---
paneles <- Filter(Negate(is.null), list(g6 = g6, g7 = g7, g_rank = g_rank))
anchos <- c(g6 = 1.15, g7 = 1, g_rank = 0.85)[names(paneles)]

panel_mapas <- wrap_plots(paneles, nrow = 1, widths = unname(anchos)) +
  plot_annotation(
    title = "Informalidad laboral en el Perú, 2025",
    caption = fuente,
    theme = theme(plot.title = element_text(face = "bold", size = 20, color = col_txt),
                  plot.caption = element_text(color = col_gris, size = 9, hjust = 0),
                  plot.background = element_rect(fill = "white", color = NA))
  )
print(panel_mapas)

# Tamaño fijo y alta resolución (así siempre sale igual)
ggsave(file.path(carpeta_mapas, "panel_mapas_informalidad.png"), panel_mapas,
       width = 20, height = 8.5, dpi = 300, bg = "white")
guardar(panel_mapas, "g4_panel_mapas_informalidad", 20, 8.5)























#                     4. Segmento prioritario 
# Entre los segmentos (zona x edad x educación) con tasa de informalidad
# mayor al promedio nacional, se prioriza el que tiene más trabajadores
# informales (con al menos 100 casos en la muestra).

segmentos <- base %>%
  filter(!is.na(area), !is.na(grupo_edad), !is.na(educ)) %>%
  tabla_inf(area, grupo_edad, educ) %>%
  mutate(segmento = paste(area, grupo_edad, educ, sep = " | "),
         pct_informales_pais = 100 * informales / sum(informales))

candidatos <- segmentos %>%
  filter(n_muestra >= 100, tasa_informal > tasa_nac) %>%
  arrange(desc(informales))

if (nrow(candidatos) == 0) stop("Ningún segmento supera el promedio nacional.")

write.csv(candidatos, "tablas/07_segmentos_candidatos.csv", row.names = FALSE)
print(head(candidatos, 10))

seg <- candidatos[1, ]

base <- base %>%
  mutate(en_segmento = coalesce(
    area == seg$area &
      as.character(grupo_edad) == as.character(seg$grupo_edad) &
      as.character(educ) == as.character(seg$educ),
    FALSE))










# 5.                    Informalidad y pobreza

# 5.1 Pobreza del hogar según condición laboral (Gráfico 5) -----------------
# Se pondera con el factor de expansión del trabajador (fac500a)

pobreza_condicion <- function(df, ambito) {
  df %>%
    filter(!is.na(pobre_cat)) %>%
    group_by(condicion, pobre_cat) %>%
    summarise(w = sum(fac500a), .groups = "drop") %>%
    group_by(condicion) %>%
    mutate(pct = 100 * w / sum(w), ambito = ambito) %>%
    ungroup()
}

pob_final <- bind_rows(
  pobreza_condicion(base, "Total nacional"),
  pobreza_condicion(filter(base, en_segmento), "Segmento priorizado")
)
pob_final$ambito <- factor(pob_final$ambito, levels = c("Total nacional", "Segmento priorizado"))
print(pob_final)
write.csv(pob_final, "tablas/08_pobreza_condicion.csv", row.names = FALSE)

# Tasa de pobreza (pobre extremo + no extremo) por condición
tasa_pobreza <- pob_final %>%
  filter(pobre_cat != "No pobre") %>%
  group_by(ambito, condicion) %>%
  summarise(tasa_pobreza = sum(pct), .groups = "drop")
print(tasa_pobreza)

pob_inf <- tasa_pobreza$tasa_pobreza[tasa_pobreza$ambito == "Total nacional" &
                                       tasa_pobreza$condicion == "Informal"]
pob_for <- tasa_pobreza$tasa_pobreza[tasa_pobreza$ambito == "Total nacional" &
                                       tasa_pobreza$condicion == "Formal"]

g8 <- ggplot(pob_final, aes(x = condicion, y = pct, fill = pobre_cat)) +
  geom_col(width = 0.65, color = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(pct >= 4, sprintf("%.1f%%", pct), ""),
                color = pobre_cat),
            position = position_stack(vjust = 0.5), size = 4.2, fontface = "bold",
            show.legend = FALSE) +
  facet_wrap(~ ambito) +
  scale_fill_manual(values = cols_pobreza) +
  scale_color_manual(values = c("Pobre extremo" = "white", "Pobre no extremo" = "white",
                                "No pobre" = col_txt)) +
  scale_y_continuous(labels = pct, breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(title = "La pobreza golpea más a los hogares de trabajadores informales",
       subtitle = paste0("Pobreza del hogar según condición laboral. Total nacional: ",
                         round(pob_inf, 1), "% (informales) vs ", round(pob_for, 1),
                         "% (formales)"),
       x = NULL, y = "% de ocupados", fill = NULL, caption = fuente) +
  tema +
  theme(strip.text = element_text(face = "bold", size = 12, color = col_txt),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 12, face = "bold"))
print(g8)
guardar(g8, "g5_pobreza_condicion", 11, 6.5)

# 5.2 Modelo logit ponderado (opcional) -------------------------
# Probabilidad de que el hogar del trabajador sea pobre.
# Los pesos se reescalan a media 1 para no inflar la significancia.

df_mod <- base %>%
  filter(!is.na(pobre), !is.na(sexo), !is.na(grupo_edad), !is.na(educ),
         !is.na(area)) %>%
  mutate(informal = as.integer(condicion == "Informal"),
         peso = fac500a / mean(fac500a))

modelo <- glm(pobre ~ informal + sexo + grupo_edad + educ + area,
              data = df_mod, family = quasibinomial(), weights = peso)

coef_mod <- summary(modelo)$coefficients
tabla_modelo <- data.frame(
  variable    = rownames(coef_mod),
  coeficiente = coef_mod[, 1],
  odds_ratio  = exp(coef_mod[, 1]),
  p_valor     = coef_mod[, 4],
  row.names   = NULL
)
print(tabla_modelo)
write.csv(tabla_modelo, "tablas/09_modelo_logit.csv", row.names = FALSE)




















#                         6. Conclusiones

or_inf  <- tabla_modelo$odds_ratio[tabla_modelo$variable == "informal"]

cat("\n================ CONCLUSIONES ================\n")
cat(sprintf("1. El %.1f%% de los ocupados trabaja en la informalidad.\n", tasa_nac))
cat(sprintf("2. La tasa de pobreza del hogar es %.1f%% entre informales y %.1f%% entre formales.\n",
            pob_inf, pob_for))
cat(sprintf("3. Segmento priorizado: %s (%.1f%% informal; concentra el %.1f%% de los informales).\n",
            seg$segmento, seg$tasa_informal, seg$pct_informales_pais))
cat(sprintf("4. Controlando por sexo, edad, educación y zona, el odds ratio de la informalidad sobre la pobreza del hogar es %.2f (mayor que 1: más chances de pobreza).\n",
            or_inf))
cat("==============================================\n")

# Resumen: archivos generados en tu carpeta de trabajo
cat("\nGráficos guardados en:", carpeta_graficos, "\n")
print(list.files(carpeta_graficos, pattern = "\\.png$"))

