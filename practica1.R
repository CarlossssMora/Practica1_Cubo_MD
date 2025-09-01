# install.packages(c("readr","dplyr","stringr","lubridate","tidyr","hms"))
library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(tidyr)
library(hms)


# 1) EXTRACT

in_path <- "C:/Users/guill/OneDrive/Documentos/Python/MineriaDeDatos/Practica 1/Practica1_Cubo_MD/datasets/df_final.csv"
out_dir  <- "etl_out"
dir.create(out_dir, showWarnings = FALSE)

# Cargar datos
fact_raw <- readr::read_csv(in_path, show_col_types = FALSE)

# Sanidad
stopifnot(inherits(fact_raw, c("tbl_df","data.frame")))


# 2) TRANSFORM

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

# DIMENSIONES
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

# HECHOS 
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


# 3) LOAD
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

