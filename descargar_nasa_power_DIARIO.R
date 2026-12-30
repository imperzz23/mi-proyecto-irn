# ================================================================
#  NASA POWER – DATOS DIARIOS COMPLETOS
#  Cuenca: Lat -2.8496 | Lon -78.9646
#  Período: 01-enero-2009 al 31-diciembre-2024
#  Resolución: DIARIA (mínima disponible en NASA POWER)
# ================================================================
#
#  NOTA SOBRE RESOLUCIÓN TEMPORAL EN NASA POWER:
#  - Horaria  → solo disponible para radiación solar (HOURLY)
#  - Diaria   → disponible para TODAS las variables (esta descarga)
#  - Mensual  → promedio del mes
#
#  Esta descarga usa la API "daily" que es la resolución mínima
#  para temperatura, precipitación, viento, humedad, etc.
# ================================================================

# ── 1. Paquetes ──────────────────────────────────────────────
paquetes <- c("httr", "jsonlite", "dplyr", "openxlsx")
nuevos <- paquetes[!paquetes %in% installed.packages()[,"Package"]]
if (length(nuevos) > 0)
  install.packages(nuevos, repos = "https://cloud.r-project.org")

library(httr); library(jsonlite); library(dplyr); library(openxlsx)

# ── 2. Configuración ─────────────────────────────────────────
LAT        <- -2.8496
LON        <- -78.9646
FECHA_INI  <- "20090101"
FECHA_FIN  <- "20241231"
BASE       <- "https://power.larc.nasa.gov/api/temporal/daily/point"

# ── 3. Variables a descargar ─────────────────────────────────
# NASA POWER limita a ~20 parámetros por solicitud
# Dividimos en 2 grupos

grupo1 <- paste(c(
  "T2M",           # Temperatura media a 2 m (°C)
  "T2M_MAX",       # Temperatura máxima a 2 m (°C)
  "T2M_MIN",       # Temperatura mínima a 2 m (°C)
  "T2MDEW",        # Punto de rocío a 2 m (°C)
  "RH2M",          # Humedad relativa a 2 m (%)
  "PRECTOTCORR",   # Precipitación corregida (mm/día)
  "PS",            # Presión superficial (kPa)
  "WS2M",          # Velocidad viento a 2 m (m/s)
  "WD2M",          # Dirección viento a 2 m (°)
  "WS10M"          # Velocidad viento a 10 m (m/s)
), collapse = ",")

grupo2 <- paste(c(
  "ALLSKY_SFC_SW_DWN",    # Radiación solar global (kWh/m²/día)
  "CLRSKY_SFC_SW_DWN",    # Radiación cielo despejado (kWh/m²/día)
  "ALLSKY_SFC_LW_DWN",    # Radiación onda larga (W/m²)
  "ALLSKY_KT",            # Índice de claridad (-)
  "ET0"                   # ETo FAO-56 (mm/día)
), collapse = ",")

# ── 4. NASA POWER limita a ~366 días por solicitud para daily
#       → dividimos por AÑOS y concatenamos
# ────────────────────────────────────────────────────────────
anios <- 2009:2024

descargar_anio <- function(params, anio) {
  ini <- paste0(anio, "0101")
  fin <- paste0(anio, "1231")
  url <- paste0(BASE,
                "?parameters=", params,
                "&community=AG",
                "&longitude=", LON,
                "&latitude=",  LAT,
                "&start=",     ini,
                "&end=",       fin,
                "&format=JSON")

  resp <- GET(url, timeout(120))

  if (status_code(resp) != 200) {
    cat(paste0("    ERROR ", anio, " – HTTP ", status_code(resp), "\n"))
    return(NULL)
  }

  datos <- fromJSON(content(resp, as="text", encoding="UTF-8"))
  param <- datos$properties$parameter
  vars  <- names(param)

  # Construir data.frame
  df_anio <- data.frame(
    YYYYMMDD = names(param[[vars[1]]]),
    stringsAsFactors = FALSE
  )
  for (v in vars) {
    df_anio[[v]] <- as.numeric(param[[v]])
  }
  df_anio
}

# ── 5. Descarga año por año ───────────────────────────────────
cat("================================================================\n")
cat(" NASA POWER – Descarga DIARIA\n")
cat(paste0(" Lat: ", LAT, "  |  Lon: ", LON, "\n"))
cat(paste0(" Período: 01/01/2009 – 31/12/2024  (", length(anios)*365, " días aprox)\n"))
cat("================================================================\n\n")

lista_g1 <- list()
lista_g2 <- list()

for (anio in anios) {
  cat(paste0("Descargando año ", anio, "...\n"))

  cat("  Grupo 1 (T, HR, Precip, Viento, Presión)...")
  lista_g1[[as.character(anio)]] <- descargar_anio(grupo1, anio)
  cat(" OK\n")
  Sys.sleep(1.5)   # respetar rate-limit

  cat("  Grupo 2 (Radiación, ETo)...")
  lista_g2[[as.character(anio)]] <- descargar_anio(grupo2, anio)
  cat(" OK\n")
  Sys.sleep(1.5)
}

# ── 6. Unir todos los años y grupos ──────────────────────────
cat("\nUniendo datos...\n")

df_g1 <- bind_rows(lista_g1)
df_g2 <- bind_rows(lista_g2)

# Merge por fecha
df_total <- left_join(df_g1, df_g2, by = "YYYYMMDD")

# Crear columnas de fecha legibles
df_total <- df_total |>
  mutate(
    Fecha = as.Date(YYYYMMDD, format = "%Y%m%d"),
    Anio  = as.integer(format(Fecha, "%Y")),
    Mes   = as.integer(format(Fecha, "%m")),
    Dia   = as.integer(format(Fecha, "%d")),
    DiaSemana = weekdays(Fecha),
    MesNom = month.abb[Mes]
  ) |>
  filter(!is.na(Fecha)) |>
  arrange(Fecha) |>
  # Reordenar columnas: Fecha primero
  select(Fecha, Anio, Mes, MesNom, Dia, DiaSemana,
         any_of(c("T2M","T2M_MAX","T2M_MIN","T2MDEW",
                  "RH2M","PRECTOTCORR","PS",
                  "WS2M","WD2M","WS10M",
                  "ALLSKY_SFC_SW_DWN","CLRSKY_SFC_SW_DWN",
                  "ALLSKY_SFC_LW_DWN","ALLSKY_KT","ET0")))

# Renombrar a nombres descriptivos
renombres <- c(
  T2M                  = "T_media_C",
  T2M_MAX              = "T_max_C",
  T2M_MIN              = "T_min_C",
  T2MDEW               = "T_rocio_C",
  RH2M                 = "HR_pct",
  PRECTOTCORR          = "Precip_mm_dia",
  PS                   = "Presion_kPa",
  WS2M                 = "Viento2m_ms",
  WD2M                 = "DirViento_deg",
  WS10M                = "Viento10m_ms",
  ALLSKY_SFC_SW_DWN    = "RadSolar_kWh_m2",
  CLRSKY_SFC_SW_DWN    = "RadCieloDespejado_kWh_m2",
  ALLSKY_SFC_LW_DWN    = "RadOndaLarga_Wm2",
  ALLSKY_KT            = "IndiceAclaridad",
  ET0                  = "ETo_mm_dia"
)
df_total <- df_total |> rename(any_of(renombres))

cat(paste0("Total de días descargados: ", nrow(df_total), "\n"))
cat(paste0("Variables: ", ncol(df_total) - 6, "\n\n"))

# Vista previa
cat("── Vista previa (primeros 5 días) ──\n")
print(head(df_total, 5), width = 120)

# ── 7. GUARDAR CSV ───────────────────────────────────────────
ruta_csv <- file.path(getwd(), "NASA_POWER_DIARIO_2009_2024.csv")
write.csv(df_total, ruta_csv, row.names = FALSE)
cat(paste0("\n✓ CSV guardado (", nrow(df_total), " filas x ",
           ncol(df_total), " columnas):\n  ", ruta_csv, "\n"))

# ── 8. GUARDAR EXCEL ─────────────────────────────────────────
# El Excel tiene 3 hojas:
#   INFO        → descripción de variables
#   Datos_diarios → tabla completa (todos los días)
#   Resumen_mensual → promedios/sumas por mes

cat("\nCreando Excel...\n")
wb <- createWorkbook()

# Estilos
est_tit <- createStyle(fgFill="#0D47A1", fontColour="white",
                        textDecoration="bold", fontSize=11,
                        fontName="Arial", halign="center", valign="center")
est_hdr <- createStyle(fgFill="#1565C0", fontColour="white",
                        textDecoration="bold", fontSize=10,
                        fontName="Arial", halign="center")
est_num <- createStyle(numFmt="0.00", halign="center",
                        fontName="Arial", fontSize=9)
est_alt <- createStyle(fgFill="#E3F2FD", numFmt="0.00",
                        halign="center", fontName="Arial", fontSize=9)
est_fecha <- createStyle(numFmt="YYYY-MM-DD", halign="center",
                          fontName="Arial", fontSize=9)
est_yr  <- createStyle(fgFill="#ECEFF1", textDecoration="bold",
                        halign="center", fontName="Arial", fontSize=9)

# ── Hoja INFO ──
addWorksheet(wb, "INFO")
info_df <- data.frame(
  Variable    = c("T_media_C","T_max_C","T_min_C","T_rocio_C",
                  "HR_pct","Precip_mm_dia","Presion_kPa",
                  "Viento2m_ms","DirViento_deg","Viento10m_ms",
                  "RadSolar_kWh_m2","RadCieloDespejado_kWh_m2",
                  "RadOndaLarga_Wm2","IndiceAclaridad","ETo_mm_dia"),
  Descripcion = c(
    "Temperatura media a 2 m sobre el suelo",
    "Temperatura máxima a 2 m sobre el suelo",
    "Temperatura mínima a 2 m sobre el suelo",
    "Temperatura de punto de rocío a 2 m",
    "Humedad relativa a 2 m",
    "Precipitación total corregida",
    "Presión atmosférica superficial",
    "Velocidad del viento a 2 m",
    "Dirección del viento a 2 m (0°=Norte)",
    "Velocidad del viento a 10 m",
    "Radiación solar global incidente",
    "Radiación solar con cielo despejado",
    "Radiación de onda larga descendente",
    "Índice de claridad atmosférica",
    "Evapotranspiración de referencia FAO-56"
  ),
  Unidad      = c("°C","°C","°C","°C","%","mm/día","kPa",
                  "m/s","grados","m/s","kWh/m²/día",
                  "kWh/m²/día","W/m²","-","mm/día"),
  Fuente      = rep("NASA POWER – Daily (community=AG)", 15),
  stringsAsFactors = FALSE
)

mergeCells(wb, "INFO", cols=1:4, rows=1)
writeData(wb, "INFO",
          paste0("NASA POWER – Variables diarias | Lat:",LAT,
                 " Lon:",LON," | 01/01/2009–31/12/2024"),
          startRow=1, startCol=1)
addStyle(wb, "INFO", est_tit, rows=1, cols=1:4, gridExpand=TRUE)
setRowHeights(wb, "INFO", rows=1, heights=24)
writeData(wb, "INFO", info_df, startRow=2, startCol=1,
          headerStyle=est_hdr, borders="all",
          borderStyle="thin", borderColour="#B0BEC5")
setColWidths(wb, "INFO", cols=1:4, widths=c(28,50,14,38))
for(i in 1:nrow(info_df)){
  addStyle(wb,"INFO",
           if(i%%2==0) createStyle(fgFill="#E3F2FD",fontName="Arial",fontSize=10)
           else createStyle(fontName="Arial",fontSize=10),
           rows=i+2, cols=1:4, gridExpand=TRUE)
}

# ── Hoja Datos_diarios ──
addWorksheet(wb, "Datos_diarios")
nc <- ncol(df_total)
mergeCells(wb, "Datos_diarios", cols=1:nc, rows=1)
writeData(wb, "Datos_diarios",
          paste0("NASA POWER – DATOS DIARIOS | Lat:",LAT,
                 " Lon:",LON," | 01/01/2009–31/12/2024"),
          startRow=1, startCol=1)
addStyle(wb, "Datos_diarios", est_tit,
         rows=1, cols=1:nc, gridExpand=TRUE)
setRowHeights(wb, "Datos_diarios", rows=1, heights=24)

writeData(wb, "Datos_diarios", df_total,
          startRow=2, startCol=1,
          headerStyle=est_hdr, borders="all",
          borderStyle="thin", borderColour="#B0BEC5")

# Colorear filas alternas (limita a 500 para no tardar demasiado en Excel)
n_muestra <- min(nrow(df_total), 500)
for(i in seq_len(n_muestra)){
  addStyle(wb, "Datos_diarios",
           if(i%%2==0) est_alt else est_num,
           rows=i+2, cols=7:nc, gridExpand=TRUE)
}
setColWidths(wb, "Datos_diarios", cols=1, widths=12)
setColWidths(wb, "Datos_diarios", cols=2:6, widths=8)
setColWidths(wb, "Datos_diarios", cols=7:nc, widths=13)

# ── Hoja Resumen_mensual ──
addWorksheet(wb, "Resumen_mensual")

meses_nom <- c("ENE","FEB","MAR","ABR","MAY","JUN",
               "JUL","AGO","SEP","OCT","NOV","DIC")
vars_num <- setdiff(names(df_total),
                    c("Fecha","Anio","Mes","MesNom","Dia","DiaSemana"))

resumen <- df_total |>
  group_by(Anio, Mes) |>
  summarise(
    across(all_of(vars_num),
           ~round(mean(.x, na.rm=TRUE), 2)),
    Precip_mm_mes = round(sum(Precip_mm_dia, na.rm=TRUE), 1),
    .groups = "drop"
  ) |>
  mutate(MesNom = factor(meses_nom[Mes], levels=meses_nom)) |>
  arrange(Anio, Mes)

mergeCells(wb, "Resumen_mensual", cols=1:ncol(resumen), rows=1)
writeData(wb, "Resumen_mensual",
          "NASA POWER – RESUMEN MENSUAL (promedios de datos diarios)",
          startRow=1, startCol=1)
addStyle(wb, "Resumen_mensual", est_tit,
         rows=1, cols=1:ncol(resumen), gridExpand=TRUE)
setRowHeights(wb, "Resumen_mensual", rows=1, heights=24)
writeData(wb, "Resumen_mensual", resumen,
          startRow=2, startCol=1,
          headerStyle=est_hdr, borders="all",
          borderStyle="thin", borderColour="#B0BEC5")
setColWidths(wb, "Resumen_mensual", cols=1:ncol(resumen),
             widths=c(7,7,rep(14, ncol(resumen)-2)))

# Reordenar hojas
worksheetOrder(wb) <- c(
  which(names(wb)=="INFO"),
  which(names(wb)=="Datos_diarios"),
  which(names(wb)=="Resumen_mensual")
)

ruta_xlsx <- file.path(getwd(), "NASA_POWER_DIARIO_2009_2024.xlsx")
saveWorkbook(wb, ruta_xlsx, overwrite=TRUE)

cat(paste0("✓ Excel guardado:\n  ", ruta_xlsx, "\n"))
cat("\n================================================================\n")
cat(" ARCHIVOS GENERADOS en: ", getwd(), "\n")
cat("----------------------------------------------------------------\n")
cat(" NASA_POWER_DIARIO_2009_2024.csv   ← todos los días en CSV\n")
cat(" NASA_POWER_DIARIO_2009_2024.xlsx  ← Excel con 3 hojas:\n")
cat("   • INFO            descripción de cada variable\n")
cat("   • Datos_diarios   5844 filas × 21 columnas\n")
cat("   • Resumen_mensual promedios por mes\n")
cat("================================================================\n")
