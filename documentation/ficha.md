# Ficha del artículo

Completa esta ficha al crear el repositorio y mantenla al día. Es el único
lugar con datos propios del artículo; el README es igual en todos los
repositorios.

## Identificación

- **Título:** Los hombres ecuatorianos dedican cada vez más tiempo a la cocina ¿Qué indican los datos?
- **Autoría:** Christian Salas Márquez
- **Fecha de publicación:** 2022-09-24
- **Artículo publicado:** https://elquantificador.org/post/valores/2022-09-24-uso-del-tiempo-cocina/
- **Categoría:** Valores y comportamiento
- **Edición:** Julio 2022-Enero 2023

## Estado

Publicado el 2022-09-24. El texto publicado está en `article/index.md` y el
PDF en `pdf/articulos/2022-09-24-cocina.pdf`. La cabecera del borrador
`documentation/archive/report/texto-articulo1.Rmd` conserva la fecha
2022-08-22.

En 2026 el repositorio se adaptó a la plantilla: `MASTER.R` corre la
extracción, la limpieza y el análisis de punta a punta y reproduce las tres
figuras y las cifras del artículo (ver "Reproducción").

## Pregunta y alcance

El artículo compara cuánto tiempo semanal dedican hombres y mujeres a cocinar o
preparar alimentos en Ecuador entre 2012 y 2019 (se toma 2019 por ser el último
año antes de la pandemia). Calcula promedios ponderados de horas semanales a
partir de dos encuestas del INEC representativas a nivel nacional, por sexo,
por grupo de edad y por provincia. La unidad de análisis es la persona (12
años o más en 2012; 5 años o más en 2019, según la población objetivo de cada
encuesta). Diseño muestral: en 2012, conglomerados `id_upm`, estratos
`dominio` y factor `fexp`; en 2019, conglomerados `upm`, estratos `estrato` y
factor `fexp`.

## Requisitos

- R 4.5.2 (versión con la que se verificó la corrida de 2026; el registro está
  en `outputs/tables/session_info.txt`).
- Paquetes de R: foreign 0.8-90, haven 2.5.5, patchwork 1.3.2, purrr 1.2.1,
  radiant.data 1.6.9, readr 2.2.0, srvyr 1.3.1, survey 4.5, tidyverse 2.0.0.
- Otros programas o pasos manuales: no se requieren. Los scripts ya no
  instalan paquetes; si falta alguno, instálalo antes de correr `MASTER.R`.

## Fuentes de datos

| Fuente | Institución | Periodo | Acceso | Script |
|---|---|---|---|---|
| Encuesta Específica de Uso del Tiempo (EUT) 2012 | INEC; metodología: https://www.ecuadorencifras.gob.ec//documentos/web-inec/Uso_Tiempo/Metodologia_EUT_2012.pdf | noviembre a diciembre de 2012 | Versionada en `data/raw/Base EUT 2012.zip`; si falta, el script la descarga del repositorio original del autor (`christianjaviersalasmarquez/ut-ec-hombres-cocina`) | `code/cleaning/00_download_eut_2012.R` |
| Encuesta Nacional Multipropósito de Hogares 2019, secciones de uso del tiempo y de personas | INEC; [catálogo ANDA](https://anda.inec.gob.ec/anda5/index.php/catalog/837) | diciembre de 2019 | Versionadas en `data/raw/` (CSV); si faltan, se leen del repositorio original del autor | `code/cleaning/01_clean_uso_tiempo.R` |

Los insumos de `data/raw/` se versionan porque el INEC no ofrece una URL de
descarga directa y estable para estos archivos (el catálogo ANDA requiere
navegar el portal). Los CSV de 2019 usan `;` como separador y `,` como
decimal. `Base EUT 2012.sav` se extrae del zip en cada corrida y no se
versiona.

## Salidas

- `data/final/ut15_ut2012.rds` y `data/final/s51p2_ut2019.rds`: bases limpias
  con las horas semanales en cocinar, el grupo de edad y la provincia.
- `outputs/graphs/grafico1-articulo1.png`: promedio de horas semanales en
  cocinar o preparar alimentos en 2012 y 2019, por sexo.
- `outputs/graphs/grafico2-articulo1.png`: lo mismo, por grupo de edad y sexo.
- `outputs/graphs/grafico3-articulo1.png`: lo mismo, por provincia y sexo.
- `outputs/tables/session_info.txt`: registro de la corrida.
- Las figuras publicadas están en `article/images/` con los mismos nombres.

## Reproducción

Verificación de noviembre de 2026 con R 4.5.2: el gráfico 1 reproduce los
promedios del texto (2012: 6,24 horas las mujeres y 0,63 los hombres; 2019:
6,43 y 1,59) y las tres figuras coinciden visualmente con las de
`article/images/`. Los archivos no son idénticos byte a byte por cambios de
versión de ggplot2.

## Cambios al adaptar el repositorio

- `code/articulo1_download.R` pasó a `code/cleaning/00_download_eut_2012.R`,
  `code/articulo1_data_manipulation.R` a `code/cleaning/01_clean_uso_tiempo.R`
  y `code/articulo1_analysis.R` a `code/analysis/01_describe_cocina.R`.
- Antes, el análisis hacía `source()` de los otros dos scripts. Ahora
  `MASTER.R` los corre en orden: la extracción deja el `.sav` en `data/raw/`
  (antes, en un directorio temporal), la limpieza guarda sus dos bases en
  `data/final/` y el análisis las lee. Los cálculos no cambiaron.
- Los bloques `if(!require()) install.packages()` se cambiaron por
  `library()`.
- `data/` pasó a `data/raw/`, `images/` a `outputs/graphs/` y `report/` a
  `documentation/archive/report/`.

## README anterior

Texto del README de este repositorio antes de adoptar el README estándar,
conservado sin cambios de contenido para no perder información.

### [Los hombres ecuatorianos dedican cada vez más tiempo a la cocina ¿Qué indican los datos?](https://elquantificador.org/post/valores/2022-09-24-uso-del-tiempo-cocina/)

El presente repositorio contiene todos los archivos necesarios para reproducir el análisis del artículo sobre el uso del tiempo.

Se tienen dos opciones para replicar el análisis:

1. Clonar el repositorio utilizando Git/ Git y GitHub y ejecutar los scripts.

2. Descargar un archivo comprimido desde la página web del repositorio y ejecutar los scripts.

En ambos casos, es necesario tener instalado el software correspondiente.

Para más información, consulta el [perfil de GitHub del autor](https://github.com/christianjaviersalasmarquez).
