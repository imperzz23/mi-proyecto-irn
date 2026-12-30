# ============================================================
#  NASA POWER – Temperatura Media Mensual (2009-2024)
#  Cuenca: Lat -2.8496 | Lon -78.9646
#  Ejecutar en RStudio o con: Rscript nasa_power_temperatura.R
# ============================================================

# ── 1. Instalar paquetes si no los tienes ───────────────────
paquetes <- c("httr", "jsonlite", "ggplot2", "dplyr",
              "tidyr", "scales", "openxlsx", "lubridate")

instalar <- paquetes[!paquetes %in% installed.packages()[,"Package"]]
if (length(instalar) > 0) {
  install.packages(instalar, repos = "https://cloud.r-project.org")
}

library(httr); library(jsonlite); library(ggplot2)
library(dplyr); library(tidyr); library(scales)
library(openxlsx); library(lubridate)

# ── 2. Parámetros de la cuenca ──────────────────────────────
LAT   <- -2.8496
LON   <- -78.9646
START <- 2009
END   <- 2024   # ajusta si necesitas otro año final

cat("==============================================\n")
cat(" Descargando datos NASA POWER...\n")
cat("==============================================\n")

# ── 3. Llamada a la API de NASA POWER ──────────────────────
url <- paste0(
  "https://power.larc.nasa.gov/api/temporal/monthly/point",
  "?parameters=T2M,T2M_MAX,T2M_MIN",
  "&community=RE",
  "&longitude=", LON,
  "&latitude=",  LAT,
  "&start=",     START,
  "&end=",       END,
  "&format=JSON"
)

respuesta <- GET(url, timeout(60))

if (status_code(respuesta) != 200) {
  stop("Error al conectar con NASA POWER. Código: ", status_code(respuesta))
}

datos_json <- content(respuesta, as = "text", encoding = "UTF-8")
datos      <- fromJSON(datos_json)

# ── 4. Extraer y ordenar los datos ──────────────────────────
t2m     <- datos$properties$parameter$T2M
t2m_max <- datos$properties$parameter$T2M_MAX
t2m_min <- datos$properties$parameter$T2M_MIN

# Convertir a data.frame
df_raw <- data.frame(
  yyyymm  = names(t2m),
  T_media = as.numeric(t2m),
  T_max   = as.numeric(t2m_max),
  T_min   = as.numeric(t2m_min),
  stringsAsFactors = FALSE
) %>%
  mutate(
    Año  = as.integer(substr(yyyymm, 1, 4)),
    Mes  = as.integer(substr(yyyymm, 5, 6)),
    Fecha = as.Date(paste0(Año, "-", sprintf("%02d", Mes), "-01"))
  ) %>%
  filter(Mes != 13) %>%   # NASA incluye fila 13 = promedio anual
  arrange(Fecha)

cat("Datos descargados:", nrow(df_raw), "meses\n")
cat("Período:", min(df_raw$Año), "–", max(df_raw$Año), "\n\n")

# ── 5. Tabla pivote: años × meses ───────────────────────────
meses_lbl <- c("ENE","FEB","MAR","ABR","MAY","JUN",
                "JUL","AGO","SEP","OCT","NOV","DIC")

tabla_pivot <- df_raw %>%
  select(Año, Mes, T_media) %>%
  mutate(Mes_lbl = factor(meses_lbl[Mes], levels = meses_lbl)) %>%
  pivot_wider(names_from = Mes_lbl, values_from = T_media, id_cols = Año) %>%
  arrange(Año)

# Agregar promedio anual
tabla_pivot <- tabla_pivot %>%
  rowwise() %>%
  mutate(ANUAL = round(mean(c_across(all_of(meses_lbl)), na.rm = TRUE), 2)) %>%
  ungroup()

# Fila de promedios mensuales históricos (2009-2024)
fila_prom <- tabla_pivot %>%
  summarise(across(all_of(c(meses_lbl, "ANUAL")),
                   ~ round(mean(.x, na.rm = TRUE), 2))) %>%
  mutate(Año = "PROMEDIO") %>%
  select(Año, everything())

tabla_final <- bind_rows(
  tabla_pivot %>% mutate(Año = as.character(Año)),
  fila_prom
)

cat("──── TABLA: Temperatura Media Mensual (°C) ────\n")
print(as.data.frame(tabla_final), row.names = FALSE)
cat("\n")

# ── 6. Promedio mensual histórico para el gráfico ───────────
prom_mensual <- df_raw %>%
  group_by(Mes) %>%
  summarise(
    T_media_prom = round(mean(T_media, na.rm = TRUE), 2),
    T_max_prom   = round(mean(T_max,   na.rm = TRUE), 2),
    T_min_prom   = round(mean(T_min,   na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(Mes_lbl = factor(meses_lbl[Mes], levels = meses_lbl))

# ── 7. GRÁFICO 1: Temperatura Media Mensual Histórica ───────
colores <- list(
  media = "#E65100",   # naranja intenso (como imagen de referencia)
  max   = "#C62828",   # rojo
  min   = "#1565C0",   # azul
  banda = "#FFF3E0",   # fondo banda
  grid  = "#ECEFF1"
)

g1 <- ggplot(prom_mensual, aes(x = Mes_lbl)) +

  # Banda entre T_min y T_max
  geom_ribbon(aes(ymin = T_min_prom, ymax = T_max_prom, group = 1),
              fill = colores$banda, alpha = 0.7) +

  # Líneas Tmax y Tmin (suaves)
  geom_line(aes(y = T_max_prom, group = 1),
            color = colores$max, linewidth = 0.6, linetype = "dashed") +
  geom_line(aes(y = T_min_prom, group = 1),
            color = colores$min, linewidth = 0.6, linetype = "dashed") +

  # Línea principal T media
  geom_line(aes(y = T_media_prom, group = 1),
            color = colores$media, linewidth = 1.5) +
  geom_point(aes(y = T_media_prom),
             color = colores$media, size = 3.5, shape = 21,
             fill = "white", stroke = 2) +

  # Etiquetas de T media
  geom_text(aes(y = T_media_prom,
                label = paste0(formatC(T_media_prom, digits=1, format="f"), "°")),
            vjust = -1.4, size = 3.2, color = colores$media, fontface = "bold") +

  # Escalas
  scale_y_continuous(
    name   = "Temperatura (°C)",
    breaks = seq(floor(min(prom_mensual$T_min_prom)) - 1,
                 ceiling(max(prom_mensual$T_max_prom)) + 1, by = 1),
    expand = expansion(mult = c(0.05, 0.12))
  ) +
  scale_x_discrete(name = NULL) +

  # Títulos
  labs(
    title    = "Temperatura Media Mensual – Cuenca Hidrográfica",
    subtitle = paste0("NASA POWER  |  Lat: ", LAT, "°  Lon: ", LON,
                      "°  |  Período: ", START, "–", END),
    caption  = "Fuente: NASA POWER (power.larc.nasa.gov)  •  Parámetro: T2M\nBanda sombreada = rango Tmin–Tmax promedio"
  ) +

  # Tema
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 14, color = "#263238"),
    plot.subtitle    = element_text(size = 10, color = "#546E7A", margin = margin(b=8)),
    plot.caption     = element_text(size = 8, color = "#90A4AE", hjust = 0),
    panel.grid.major = element_line(color = colores$grid, linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(face = "bold", size = 10, color = "#37474F"),
    axis.text.y      = element_text(size = 9, color = "#546E7A"),
    axis.title.y     = element_text(size = 10, color = "#546E7A", margin = margin(r=8)),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin      = margin(16, 20, 12, 16)
  )

# ── 8. GRÁFICO 2: Serie temporal completa (año a año) ───────
g2 <- ggplot(df_raw, aes(x = Fecha, y = T_media)) +
  geom_line(color = colores$media, linewidth = 0.8, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "#1565C0",
              fill = "#BBDEFB", linewidth = 0.9, alpha = 0.25) +
  scale_x_date(
    name   = NULL,
    breaks = seq(as.Date(paste0(START,"-01-01")),
                 as.Date(paste0(END,  "-12-01")), by = "2 years"),
    labels = date_format("%Y")
  ) +
  scale_y_continuous(
    name   = "T media (°C)",
    expand = expansion(mult = c(0.05, 0.08))
  ) +
  labs(
    title    = "Serie Temporal – Temperatura Media Mensual",
    subtitle = paste0("NASA POWER  |  Lat: ", LAT, "°  Lon: ", LON,
                      "°  |  ", START, "–", END,
                      "  (línea azul = tendencia lineal)"),
    caption  = "Fuente: NASA POWER (power.larc.nasa.gov)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 14, color = "#263238"),
    plot.subtitle    = element_text(size = 10, color = "#546E7A", margin = margin(b=8)),
    plot.caption     = element_text(size = 8, color = "#90A4AE", hjust = 0),
    panel.grid.major = element_line(color = colores$grid, linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.text        = element_text(size = 9, color = "#546E7A"),
    axis.title.y     = element_text(size = 10, color = "#546E7A", margin = margin(r=8)),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin      = margin(16, 20, 12, 16)
  )

# ── 9. Guardar gráficos ─────────────────────────────────────
ggsave("T_media_mensual_historica.png", plot = g1,
       width = 10, height = 6, dpi = 180, bg = "white")

ggsave("T_media_serie_temporal.png", plot = g2,
       width = 12, height = 5, dpi = 180, bg = "white")

cat("Gráficos guardados:\n")
cat("  → T_media_mensual_historica.png\n")
cat("  → T_media_serie_temporal.png\n\n")

# ── 10. Exportar tabla a Excel ──────────────────────────────
wb <- createWorkbook()
addWorksheet(wb, "T_media_mensual")
addWorksheet(wb, "Datos_completos")

# Estilos
hs_azul  <- createStyle(fgFill = "#1565C0", fontColour = "white",
                         textDecoration = "bold", halign = "center",
                         fontSize = 10, fontName = "Arial")
hs_prom  <- createStyle(fgFill = "#E65100", fontColour = "white",
                         textDecoration = "bold", halign = "center",
                         fontSize = 10, fontName = "Arial")
st_num   <- createStyle(numFmt = "0.00", halign = "center",
                         fontName = "Arial", fontSize = 10)
st_alt   <- createStyle(fgFill = "#E3F2FD", halign = "center",
                         fontName = "Arial", fontSize = 10, numFmt = "0.00")
st_yr    <- createStyle(textDecoration = "bold", halign = "center",
                         fontName = "Arial", fontSize = 10,
                         fgFill = "#ECEFF1")

# Hoja 1 – tabla pivote
writeData(wb, "T_media_mensual", tabla_final, startRow = 2, startCol = 1,
          headerStyle = hs_azul, borders = "all",
          borderStyle = "thin", borderColour = "#BDBDBD")

# Pintar fila PROMEDIO
last_r <- nrow(tabla_final) + 2
addStyle(wb, "T_media_mensual",
         createStyle(fgFill = "#FFF3E0", fontColour = "#E65100",
                     textDecoration = "bold", halign = "center",
                     numFmt = "0.00", fontName = "Arial", fontSize = 10),
         rows = last_r, cols = 1:ncol(tabla_final), gridExpand = TRUE)

# Anchos de columna
setColWidths(wb, "T_media_mensual", cols = 1, widths = 10)
setColWidths(wb, "T_media_mensual", cols = 2:ncol(tabla_final), widths = 7.5)

# Fila título
mergeCells(wb, "T_media_mensual", cols = 1:ncol(tabla_final), rows = 1)
writeData(wb, "T_media_mensual",
          paste0("TEMPERATURA MEDIA MENSUAL (°C) – NASA POWER  |  Lat:", LAT,
                 "  Lon:", LON, "  |  ", START, "–", END),
          startRow = 1, startCol = 1)
addStyle(wb, "T_media_mensual",
         createStyle(fgFill = "#0D47A1", fontColour = "white",
                     textDecoration = "bold", fontSize = 12,
                     fontName = "Arial", halign = "center",
                     valign = "center"),
         rows = 1, cols = 1:ncol(tabla_final), gridExpand = TRUE)
setRowHeights(wb, "T_media_mensual", rows = 1, heights = 28)

# Hoja 2 – datos completos
writeData(wb, "Datos_completos", df_raw %>%
            select(Fecha, Año, Mes, T_media, T_max, T_min),
          headerStyle = hs_azul, borders = "all",
          borderStyle = "thin", borderColour = "#BDBDBD")

setColWidths(wb, "Datos_completos", cols = 1:6,
             widths = c(12, 7, 7, 10, 10, 10))

saveWorkbook(wb, "NASA_POWER_Temperatura_Cuenca.xlsx", overwrite = TRUE)

cat("Excel guardado: NASA_POWER_Temperatura_Cuenca.xlsx\n")
cat("  Hoja 1: T_media_mensual  (tabla año × mes)\n")
cat("  Hoja 2: Datos_completos  (serie completa con Tmax, Tmin)\n\n")
cat("==============================================\n")
cat(" ¡Todo listo!\n")
cat("==============================================\n")
