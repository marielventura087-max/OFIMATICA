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

setwd(ruta_proyecto)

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
# Rojo = informal (alerta), gris azulado = formal
col_inf <- "#C0392B"
col_for <- "#34495E"

# Escala de alerta para los mapas (amarillo -> rojo oscuro)
cols_alerta <- c("#FFF3B0", "#FDB863", "#E8590C", "#B71C1C", "#7F0000")

fuente <- "Elaboración propia con información del INEI - ENAHO 2025"

tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(color = "grey40", size = 8, hjust = 0),
        panel.grid.minor = element_blank(),
        legend.position = "bottom")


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

# 2.1 Condición de informalidad (Grafico 1)---------------------------------
res_condicion <- base %>%
  group_by(condicion) %>%
  summarise(ocupados = sum(fac500a), .groups = "drop") %>%
  mutate(porcentaje = 100 * ocupados / sum(ocupados))

print(res_condicion)
write.csv(res_condicion, "tablas/01_condicion_informalidad.csv", row.names = FALSE)

tasa_nac <- res_condicion$porcentaje[res_condicion$condicion == "Informal"]

g1 <- ggplot(res_condicion, aes(x = condicion, y = porcentaje, fill = condicion)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(porcentaje, 1), "%\n(",
                               round(ocupados / 1e6, 1), " M)")),
            vjust = -0.3, size = 4.2, lineheight = 0.95) +
  scale_fill_manual(values = c("Informal" = col_inf, "Formal" = col_for)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Condición de informalidad de los ocupados",
       subtitle = "Perú, 2025",
       x = NULL, y = "Porcentaje de ocupados", caption = fuente) +
  tema
print(g1)

# 2.2 Ingreso laboral mensual -----------------------------------
print(estadisticos(base$ingreso_mes))

med_ing <- mediana_pond(base$ingreso_mes, base$fac500a)

g2 <- base %>%
  filter(!is.na(ingreso_mes), ingreso_mes > 0) %>%
  ggplot(aes(x = ingreso_mes, weight = fac500a)) +
  geom_histogram(fill = "#E57373", color = "white", bins = 35) +
  geom_vline(xintercept = med_ing, linetype = "dashed", color = col_inf,
             linewidth = 0.7) +
  annotate("text", x = med_ing, y = Inf, vjust = 1.8, hjust = -0.1,
           color = col_inf, size = 4,
           label = paste0("Mediana: S/ ", comma(round(med_ing)))) +
  scale_x_log10(breaks = c(100, 300, 1000, 3000, 10000, 30000),
                labels = label_comma(prefix = "S/ ")) +
  scale_y_continuous(labels = label_number(scale = 1e-6, suffix = " M")) +
  labs(title = "Distribución del ingreso laboral mensual",
       subtitle = "Ocupados 2025, eje horizontal en escala logarítmica",
       x = "Ingreso mensual (S/)", y = "Ocupados (millones)", caption = fuente) +
  tema
print(g2)


#                         3. Análisis bivariado 

# 3.1 Informalidad y nivel educativo ----------------------------
inf_educ <- base %>% filter(!is.na(educ)) %>% tabla_inf(educ)
print(inf_educ)
write.csv(inf_educ, "tablas/02_informalidad_educacion.csv", row.names = FALSE)

g3 <- ggplot(inf_educ, aes(x = educ, y = tasa_informal)) +
  geom_col(fill = col_inf, width = 0.65) +
  geom_text(aes(label = paste0(round(tasa_informal, 1), "%")),
            vjust = -0.4, size = 4) +
  geom_hline(yintercept = tasa_nac, linetype = "dashed", color = "grey30") +
  scale_x_discrete(labels = label_wrap(16)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Tasa de informalidad según nivel educativo",
       subtitle = paste0("Línea punteada: promedio nacional (", round(tasa_nac, 1), "%)"),
       x = NULL, y = "% de ocupados informales", caption = fuente) +
  tema
print(g3)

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

g6 <- NULL   # mapa general
g7 <- NULL   # mapa del departamento más informal

# Tema común de los mapas
tema_mapa <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(size = 9),
        plot.margin = margin(8, 8, 8, 8),
        legend.position = "bottom",
        legend.title = element_text(size = 8),
        legend.key.width = unit(1.8, "cm"),
        legend.key.height = unit(0.3, "cm"))

# --- Gráfico A: mapa general del Perú ---
if (!is.null(mapa_peru)) {
  inf_dep_llave <- inf_dep %>% mutate(llave = normaliza(depto))
  
  sin_match <- setdiff(inf_dep_llave$llave, mapa_peru$llave)
  if (length(sin_match) > 0) {
    warning("Departamentos sin correspondencia en el mapa: ",
            paste(sin_match, collapse = ", "))
  }
  
  mapa_inf <- left_join(mapa_peru, inf_dep_llave, by = "llave")
  
  # Punto dentro de cada departamento para colocar su nombre
  centros <- suppressWarnings(st_point_on_surface(mapa_inf))
  mapa_inf$lon <- st_coordinates(centros)[, 1]
  mapa_inf$lat <- st_coordinates(centros)[, 2]
  mapa_inf$etiqueta <- ifelse(is.na(mapa_inf$tasa_informal), "",
                              paste0(mapa_inf$depto, "\n",
                                     round(mapa_inf$tasa_informal, 1), "%"))
  
  g6 <- ggplot(mapa_inf) +
    geom_sf(aes(fill = tasa_informal), color = "white", linewidth = 0.3) +
    # contorno negro al departamento más informal
    geom_sf(data = filter(mapa_inf, depto == dep_top),
            fill = NA, color = "black", linewidth = 1) +
    geom_text_repel(data = st_drop_geometry(mapa_inf),
                    aes(x = lon, y = lat, label = etiqueta),
                    size = 2.3, lineheight = 0.9,
                    bg.color = "white", bg.r = 0.12,
                    segment.color = "grey35", segment.size = 0.25,
                    min.segment.length = 0.1, max.overlaps = Inf, seed = 10) +
    scale_fill_gradientn(colors = cols_alerta, na.value = "grey90",
                         labels = function(x) paste0(x, "%")) +
    labs(title = "Informalidad laboral por departamento",
         subtitle = paste0("Perú, 2025 (promedio nacional: ", round(tasa_nac, 1), "%)"),
         fill = "% de ocupados informales") +
    tema_mapa
  
  # --- Gráfico B: departamento más informal y su provincia más informal ---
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
    mapa_prov <- left_join(mapa_prov, inf_prov, by = "cod_prov")
    nom_top <- mapa_prov$NAME_2[mapa_prov$cod_prov == top_prov$cod_prov][1]
    
    cen_p <- suppressWarnings(st_point_on_surface(mapa_prov))
    mapa_prov$lon <- st_coordinates(cen_p)[, 1]
    mapa_prov$lat <- st_coordinates(cen_p)[, 2]
    mapa_prov$etiqueta <- ifelse(is.na(mapa_prov$tasa_informal), "",
                                 paste0(mapa_prov$NAME_2, "\n",
                                        round(mapa_prov$tasa_informal, 1), "%"))
    
    g7 <- ggplot(mapa_prov) +
      geom_sf(aes(fill = tasa_informal), color = "white", linewidth = 0.3) +
      geom_sf(data = filter(mapa_prov, cod_prov == top_prov$cod_prov),
              fill = NA, color = "black", linewidth = 1.1) +
      geom_text_repel(data = st_drop_geometry(mapa_prov),
                      aes(x = lon, y = lat, label = etiqueta),
                      size = 2.5, lineheight = 0.9,
                      bg.color = "white", bg.r = 0.12,
                      segment.color = "grey35", segment.size = 0.25,
                      max.overlaps = Inf, seed = 10) +
      scale_fill_gradientn(colors = cols_alerta, na.value = "grey90",
                           labels = function(x) paste0(x, "%")) +
      labs(title = paste0(dep_top, ": ", nom_top, " es la provincia más informal"),
           subtitle = paste0("Tasa de ", round(top_prov$tasa_informal, 1),
                             "% (provincias con 30+ casos en la muestra)"),
           fill = "informalidad en %") +
      tema_mapa
  } else {
    cat("No se cruzaron las provincias con el mapa (revisar códigos CC_2).\n")
  }
}

# --- Gráfico C: ranking top 3 de departamentos más informales ---
top3 <- inf_dep %>%
  slice_head(n = 3) %>%
  mutate(depto = paste0(row_number(), ". ", depto),
         depto = factor(depto, levels = rev(depto)))

g_rank <- ggplot(top3, aes(x = depto, y = tasa_informal, fill = tasa_informal)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(tasa_informal, 1), "%")),
            hjust = -0.15, size = 4, fontface = "bold") +
  coord_flip() +
  scale_fill_gradient(low = "#E8590C", high = "#7F0000") +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0))) +
  labs(title = "Top 3 departamentos más informales",
       subtitle = "Ranking por tasa de informalidad",
       x = NULL, y = "% de ocupados informales") +
  tema +
  theme(panel.grid.major.y = element_blank())

# --- Panel final: se muestra todo junto de una sola vez ---
paneles <- Filter(Negate(is.null), list(g6, g7, g_rank))

panel_mapas <- wrap_plots(paneles, nrow = 1) +
  plot_annotation(
    title = "Informalidad laboral en el Perú, 2025",
    caption = fuente,
    theme = theme(plot.title = element_text(face = "bold", size = 15),
                  plot.caption = element_text(color = "grey40", size = 8, hjust = 0))
  )

print(panel_mapas)

# Se guarda en alta resolución con tamaño fijo (así siempre sale igual)
ggsave("mapa_peru/panel_mapas_informalidad.png", panel_mapas,
       width = 20, height = 8, dpi = 300, bg = "white")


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

# 5.1 Pobreza del hogar según condición laboral -----------------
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
print(pob_final)
write.csv(pob_final, "tablas/08_pobreza_condicion.csv", row.names = FALSE)

g8 <- ggplot(pob_final, aes(x = condicion, y = pct, fill = pobre_cat)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = ifelse(pct >= 3, paste0(round(pct, 1), "%"), "")),
            position = position_stack(vjust = 0.5), size = 3.5, color = "black") +
  facet_wrap(~ ambito) +
  scale_fill_manual(values = c("Pobre extremo" = "#7F0000",
                               "Pobre no extremo" = "#E8590C",
                               "No pobre" = "#BDC3C7")) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Nivel de pobreza del hogar según condición laboral",
       subtitle = "Total nacional y segmento priorizado",
       x = NULL, y = "% de ocupados", fill = NULL, caption = fuente) +
  tema +
  theme(strip.text = element_text(face = "bold"))
print(g8)

# Tasa de pobreza (pobre extremo + no extremo) por condición
tasa_pobreza <- pob_final %>%
  filter(pobre_cat != "No pobre") %>%
  group_by(ambito, condicion) %>%
  summarise(tasa_pobreza = sum(pct), .groups = "drop")
print(tasa_pobreza)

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
pob_inf <- tasa_pobreza$tasa_pobreza[tasa_pobreza$ambito == "Total nacional" &
                                       tasa_pobreza$condicion == "Informal"]
pob_for <- tasa_pobreza$tasa_pobreza[tasa_pobreza$ambito == "Total nacional" &
                                       tasa_pobreza$condicion == "Formal"]

cat("\n================ CONCLUSIONES ================\n")
cat(sprintf("1. El %.1f%% de los ocupados trabaja en la informalidad.\n", tasa_nac))
cat(sprintf("2. La tasa de pobreza del hogar es %.1f%% entre informales y %.1f%% entre formales.\n",
            pob_inf, pob_for))
cat(sprintf("3. Segmento priorizado: %s (%.1f%% informal; concentra el %.1f%% de los informales).\n",
            seg$segmento, seg$tasa_informal, seg$pct_informales_pais))
cat(sprintf("4. Controlando por sexo, edad, educación y zona, el odds ratio de la informalidad sobre la pobreza del hogar es %.2f (mayor que 1: más chances de pobreza).\n",
            or_inf))
cat("==============================================\n")