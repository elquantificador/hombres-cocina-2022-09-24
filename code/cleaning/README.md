# Cleaning

## Propósito

Descarga y limpieza de cada fuente. Un script por fuente y etapa.

## Contenido

- `00_download_eut_2012.R`: extrae `Base EUT 2012.sav` del zip de
  `data/raw/` (si falta el zip, lo descarga del repositorio original del
  autor).
- `01_clean_uso_tiempo.R`: lee la EUT 2012 y la Multipropósito 2019, calcula
  las horas semanales en cocinar y los grupos de edad y provincia, y escribe
  las bases limpias en `data/final/`.

## Convención de nombres

`NN_download_<fuente>.R` y `NN_clean_<base>.R`.

## Dependencias

Lee `data/raw/`.
