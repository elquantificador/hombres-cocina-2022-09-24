# ============================================================
# Exportar los datos de los gráficos interactivos
# Author: Daniel Sánchez Pazmiño
# Purpose: Escribir un JSON por gráfico del artículo para la versión
#   interactiva (Observable Plot) en elquantificador.org. Repite las
#   medias ponderadas de code/analysis/01_describe_cocina.R con el mismo
#   diseño muestral (UPM, dominio o estrato y factor de expansión) y
#   guarda la media, su intervalo de confianza de 95% y la etiqueta que
#   muestra el gráfico publicado.
# Inputs:  data/final/ut15_ut2012.rds, data/final/s51p2_ut2019.rds
# Outputs: outputs/observable/grafico1.json, grafico2.json, grafico3.json
# ============================================================

# 0. Setup ----

library(dplyr)
library(haven)
library(jsonlite)
library(purrr)
library(srvyr)
library(stringr)

output_dir <- "outputs/observable"
script_path <- "code/analysis/02_export_observable_json.R"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Colores, notas y títulos copiados de los gráficos publicados

sex_palette <- list(Hombre = "#647A8F", Mujer = "#FFAC8E")

year_panels <- list(
  list(id = "2012", title = "2012",
       note = "Fuente: Encuesta Específica de Uso del Tiempo EUT 2012"),
  list(id = "2019", title = "2019",
       note = "Fuente: Encuesta Multipropósito 2019")
)

error_note <- paste(
  "Nota: Las barras de error representan intervalos de confianza de 95%",
  "para la media"
)

title_stem <- paste(
  "Promedio de horas semanales en cocinar o preparar alimentos en 2012 y",
  "2019"
)

age_short <- c(
  "Edad entre 12 y 19 años" = "12 a 19",
  "Edad entre 20 y 29 años" = "20 a 29",
  "Edad entre 30 y 39 años" = "30 a 39",
  "Edad entre 40 y 49 años" = "40 a 49",
  "Edad entre 50 y 59 años" = "50 a 59",
  "Edad entre 60 y 69 años" = "60 a 69",
  "Edad mayor a 70 años" = "70 o más"
)

# 1. Read inputs ----

# El estrato de 2012 llega como columna etiquetada de haven; survey no la
# acepta como estrato, así que se usa su código numérico.

ut_2012 <- readRDS("data/final/ut15_ut2012.rds") |>
  mutate(dominio = zap_labels(dominio))

ut_2019 <- readRDS("data/final/s51p2_ut2019.rds")

# 2. Prepare survey designs ----

design_2012 <- ut_2012 |>
  as_survey_design(ids = id_upm, strata = dominio, weights = fexp, nest = TRUE)

design_2019 <- ut_2019 |>
  as_survey_design(ids = upm, strata = estrato, weights = fexp, nest = TRUE)

designs <- list("2012" = design_2012, "2019" = design_2019)

# 3. Calculate estimates ----

# La pregunta se hace a personas de 12 años o más; los NA son los menores,
# por eso la media excluye los NA. El intervalo es media +/- 1,96 errores
# estándar, como en las barras de error publicadas, y la etiqueta redondea
# a dos decimales igual que geom_text(round(media, 2)).

cooking_means <- function(design, ...) {
  design |>
    group_by(...) |>
    summarise(
      media = survey_mean(t_horas_cocina, vartype = "se", na.rm = TRUE)
    ) |>
    ungroup()
}

as_rows <- function(estimates, year, category) {
  estimates |>
    transmute(
      panel = year,
      category = as.character({{ category }}),
      series = as.character(sexo),
      value = round(media, 4),
      low = round(media - 1.96 * media_se, 4),
      high = round(media + 1.96 * media_se, 4),
      label = str_replace(as.character(round(media, 2)), "\\.", ",")
    )
}

by_sex <- imap(designs, \(design, year) {
  cooking_means(design, sexo) |> as_rows(year, sexo)
}) |>
  list_rbind()

by_age <- imap(designs, \(design, year) {
  cooking_means(design, edad_rango, sexo) |>
    filter(edad_rango != "Edad entre 0 y 11 años") |>
    as_rows(year, edad_rango)
}) |>
  list_rbind()

by_province <- imap(designs, \(design, year) {
  cooking_means(design, prov, sexo) |>
    filter(prov %in% c("Azuay", "Guayas", "Pichincha")) |>
    as_rows(year, prov)
}) |>
  list_rbind()

# 4. Write outputs ----

# Los tres gráficos comparten la forma del JSON: un panel por año, barras
# por sexo y el intervalo de confianza en low y high.

shared_config <- list(
  panel = "panel",
  category = "category",
  series = "series",
  value = "value",
  low = "low",
  high = "high",
  label = "label",
  panels = year_panels,
  series_order = c("Hombre", "Mujer"),
  palette = sex_palette,
  legend_title = "Sexo",
  value_label = "Promedio de horas semanales",
  decimals = 2,
  source_note = error_note
)

chart_specs <- list(
  list(
    id = "grafico1",
    rows = by_sex,
    config = list(
      title = paste(title_stem, "(por sexo)"),
      mark = "bar",
      category_order = c("Hombre", "Mujer"),
      bar_width = 0.5,
      value_domain = c(0, 8.5),
      hide_value_axis = TRUE
    )
  ),
  list(
    id = "grafico2",
    rows = by_age,
    config = list(
      title = paste(title_stem, "(por grupo de edad y por sexo)"),
      mark = "bar-horizontal",
      category_order = names(age_short),
      category_mobile_labels = as.list(age_short),
      value_domain = c(0, 12.5),
      value_ticks = c(0, 4, 8, 12),
      height = 520,
      height_compact = 470
    )
  ),
  list(
    id = "grafico3",
    rows = by_province,
    config = list(
      title = paste(title_stem, "(por provincia y por sexo)"),
      mark = "bar",
      category_order = c("Azuay", "Guayas", "Pichincha"),
      value_domain = c(0, 8),
      hide_value_axis = TRUE
    )
  )
)

walk(chart_specs, \(spec) {
  payload <- list(
    id = paste0("cocina-2022-", spec$id),
    kind = "panel-ci",
    config = c(spec$config, shared_config),
    source_script = script_path,
    data = spec$rows
  )
  write_json(
    payload,
    file.path(output_dir, paste0(spec$id, ".json")),
    auto_unbox = TRUE,
    pretty = TRUE,
    digits = NA
  )
})

message("JSON de los gráficos interactivos escritos en ", output_dir)
