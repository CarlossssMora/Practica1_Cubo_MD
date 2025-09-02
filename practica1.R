# install.packages(c("readr","dplyr","stringr","lubridate","tidyr","hms"))
library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(tidyr)
library(hms)

# =========================
# 1) EXTRACT
# =========================
in_path <- "C:/Users/guill/OneDrive/Documentos/Python/MineriaDeDatos/Practica 1/Practica1_Cubo_MD/datasets/df_final.csv"
out_dir  <- "etl_out"
dir.create(out_dir, showWarnings = FALSE)

# Cargar datos
fact_raw <- readr::read_csv(in_path, show_col_types = FALSE)

# Sanidad
stopifnot(inherits(fact_raw, c("tbl_df","data.frame")))

# =========================
# 2) TRANSFORM
# =========================
fact_raw <- fact_raw %>%
  mutate(
    Date = as.Date(Date),
    Time = str_replace_na(Time, "00:00:00"),
    Time = str_replace(Time, "(\\d{2}:\\d{2}:\\d{2})\\..+$", "\\1"),
    Time = if_else(str_detect(Time, "^\\d{2}:\\d{2}:\\d{2}$"), Time, "00:00:00"),
    Time = hms::as_hms(Time),
    DateKey = as.integer(format(Date, "%Y%m%d")),
    TimeKey = as.integer(str_replace(format(Time, "%H%M%S"), "NA", "000000"))
  ) %>%
  mutate(
    `Item Name`     = str_squish(`Item Name`),
    `Category Name` = str_squish(`Category Name`)
  )

# Medidas derivadas
if (!("Total Sold" %in% names(fact_raw))) {
  fact_raw <- fact_raw %>%
    mutate(`Total Sold` = `Quantity Sold (kilo)` * `Unit Selling Price (RMB/kg)`)
}
fact_raw <- fact_raw %>% mutate(Transactions = 1L)

# --- DIMENSIONES ---
DimItem <- fact_raw %>%
  distinct(`Item Code`, `Item Name`, `Category Code`, `Category Name`) %>%
  arrange(`Item Code`) %>%
  mutate(ItemKey = dplyr::dense_rank(`Item Code`)) %>%
  select(ItemKey, `Item Code`, `Item Name`, `Category Code`, `Category Name`)

date_seq <- tibble(Date = seq(min(fact_raw$Date, na.rm = TRUE),
                              max(fact_raw$Date, na.rm = TRUE), by = "day"))
DimDate <- date_seq %>%
  transmute(
    DateKey   = as.integer(format(Date, "%Y%m%d")),
    Date      = Date,
    Day       = day(Date),
    DayName   = wday(Date, label = TRUE, abbr = TRUE, week_start = 1),
    Week      = isoweek(Date),
    Month     = month(Date),
    MonthName = month(Date, label = TRUE, abbr = TRUE),
    Quarter   = quarter(Date),
    Year      = year(Date)
  )

DimTime <- fact_raw %>%
  filter(!is.na(Time)) %>%
  transmute(
    TimeKey = as.integer(format(Time, "%H%M%S")),
    Time    = Time,
    Hour    = hour(Time),
    Minute  = minute(Time),
    Second  = second(Time),
    DayPart = case_when(
      Hour >= 6  & Hour < 12 ~ "Mañana",
      Hour >= 12 & Hour < 18 ~ "Tarde",
      Hour >= 18 & Hour <= 23 ~ "Noche",
      TRUE ~ "Madrugada"
    )
  ) %>%
  distinct() %>%
  arrange(TimeKey)

# --- HECHOS ---
df_items_keys <- DimItem %>% select(ItemKey, `Item Code`)

FactSales <- fact_raw %>%
  left_join(df_items_keys, by = "Item Code") %>%
  transmute(
    DateKey,
    TimeKey,
    ItemKey,
    `Item Code`,
    `Item Name`,
    `Category Code`,
    `Category Name`,
    QuantitySold = `Quantity Sold (kilo)`,
    UnitSellingPrice = `Unit Selling Price (RMB/kg)`,
    TotalSold = `Total Sold`,
    LossRatePct = `Loss Rate (%)`,
    Transactions = Transactions
  )

val_rows <- nrow(FactSales)
pct_missing_itemkey <- mean(is.na(FactSales$ItemKey)) * 100
message(sprintf("Filas en FactSales: %s | %%ItemKey NA: %.2f%%", val_rows, pct_missing_itemkey))

# =========================
# 3) LOAD
# =========================
readr::write_csv(DimItem,   file.path(out_dir, "DimItem.csv"))
readr::write_csv(DimDate,   file.path(out_dir, "DimDate.csv"))
readr::write_csv(DimTime,   file.path(out_dir, "DimTime.csv"))
readr::write_csv(FactSales, file.path(out_dir, "FactSales.csv"))

# Agregados (HOLAP-lite)
Agg_Month_Item <- FactSales %>%
  left_join(DimDate %>% select(DateKey, Year, Month, MonthName, Quarter), by = "DateKey") %>%
  group_by(Year, Month, MonthName, Quarter, ItemKey, `Item Name`, `Category Name`) %>%
  summarise(
    Qty = sum(QuantitySold, na.rm = TRUE),
    Rev = sum(TotalSold,    na.rm = TRUE),
    Tx  = sum(Transactions, na.rm = TRUE),
    .groups = "drop"
  )
readr::write_csv(Agg_Month_Item, file.path(out_dir, "Agg_Month_Item.csv"))

message("ETL completado. Archivos generados en carpeta: ", normalizePath(out_dir))

library(readr)
library(dplyr)
library(plotly)

# 1) Cargar hechos y DimDate
FactSales <- read_csv("etl_out/FactSales.csv", show_col_types = FALSE)
DimDate   <- read_csv("etl_out/DimDate.csv",   show_col_types = FALSE)

# 2) Unir SOLO lo necesario de la dimensión de fecha
ventas_mensuales <- FactSales %>%
  left_join(DimDate %>% select(DateKey, Year, Month, MonthName), by = "DateKey") %>%
  group_by(Year, Month, MonthName, `Item Name`) %>%
  summarise(
    TotalQty = sum(QuantitySold, na.rm = TRUE),
    TotalRev = sum(TotalSold,    na.rm = TRUE),
    .groups  = "drop"
  )

# 3) Ordenar meses en su secuencia natural (ene→dic)
ventas_mensuales <- ventas_mensuales %>%
  arrange(Year, Month) %>%
  mutate(
    MonthName = factor(MonthName, levels = unique(MonthName))
  )

# 4) Gráfico interactivo por producto y mes
plot_ly(
  ventas_mensuales,
  x = ~MonthName,
  y = ~TotalQty,
  color = ~`Item Name`,
  type = "bar"
) %>%
  layout(
    title = "Cantidad vendida por producto y mes",
    xaxis = list(title = "Mes"),
    yaxis = list(title = "Cantidad (kilos)")
  )


library(readr)
library(dplyr)
library(plotly)

# --- 1) Cargar hechos y DimDate ---
FactSales <- read_csv("etl_out/FactSales.csv", show_col_types = FALSE)
DimDate   <- read_csv("etl_out/DimDate.csv",   show_col_types = FALSE)

# --- 2) Agregar por Año-Mes-Producto (Cantidad e Ingreso) ---
vm <- FactSales %>%
  left_join(DimDate %>% select(DateKey, Year, Month, MonthName), by = "DateKey") %>%
  group_by(Year, Month, MonthName, `Item Name`) %>%
  summarise(
    TotalQty = sum(QuantitySold, na.rm = TRUE),
    TotalRev = sum(TotalSold,    na.rm = TRUE),
    .groups  = "drop"
  )

# --- 3) (Opcional) quedarnos con los Top-N productos por volumen total ---
TOP_N <- 15
top_items <- vm %>%
  group_by(`Item Name`) %>%
  summarise(Q = sum(TotalQty, na.rm = TRUE), .groups = "drop") %>%
  slice_max(Q, n = TOP_N) %>%
  pull(`Item Name`)

vm_top <- vm %>% filter(`Item Name` %in% top_items)

# --- 4) Mapear ejes del "cubo" ---
# X: años como índices 0..k
anios <- sort(unique(vm_top$Year))
x_map <- setNames(seq_along(anios) - 1, anios)

# Y: productos como índices 0..m
items <- sort(unique(vm_top$`Item Name`))
y_map <- setNames(seq_along(items) - 1, items)

# Z: meses 1..12 (también mostramos su nombre)
z_vals   <- 1:12
z_names  <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")

vm_top <- vm_top %>%
  mutate(
    x = x_map[as.character(Year)],
    y = y_map[`Item Name`],
    z = Month,                       # 1..12
    size_pt = pmax(6, sqrt(TotalQty)), # tamaño proporcional (ajusta si quieres)
    label = paste0(
      "Prod: ", `Item Name`,
      "<br>Año: ", Year,
      "<br>Mes: ", MonthName,
      "<br>Qty: ", round(TotalQty, 1),
      "<br>Ingresos: ", round(TotalRev, 1)
    )
  )

# --- 5) "Cubo" 3D (scatter3d) ---
fig <- plot_ly(
  data = vm_top,
  x = ~x, y = ~y, z = ~z,
  type = "scatter3d",
  mode = "markers",
  text = ~label,
  hoverinfo = "text",
  marker = list(
    size  = vm_top$size_pt,       # tamaño ~ cantidad
    color = vm_top$TotalQty,      # color ~ cantidad (puedes cambiar a TotalRev)
    colorscale = "Viridis",
    opacity = 0.85
  )
) %>%
  layout(
    title = paste0("Cubo OLAP 3D: Año × Producto × Mes (Top ", TOP_N, " productos)"),
    scene = list(
      xaxis = list(title = "Año",   tickvals = 0:(length(anios)-1), ticktext = anios),
      yaxis = list(title = "Producto", tickvals = 0:(length(items)-1), ticktext = items),
      zaxis = list(title = "Mes",   tickvals = z_vals, ticktext = z_names)
    )
  )

fig
