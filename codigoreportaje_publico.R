rm(list = ls())

# Ejecutar desde la carpeta que contiene los CSV anuales (2019–2025).
# Opcional: Rscript codigoreportaje.R /ruta/a/los/datos
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) setwd(args[1])

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

## unificar datos

carpeta <- getwd()

archivos <- list.files(
  carpeta,
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)

archivos_accidentes <- archivos[
  grepl(
    "^20(19|2[0-5])_accidents_gu_bcn_?\\.csv$",
    basename(archivos),
    ignore.case = TRUE
  )
]

archivos_personas <- archivos[
  grepl(
    "^20(19|2[0-5])_accidents_persones_gu_bcn_?\\.csv$",
    basename(archivos),
    ignore.case = TRUE
  )
]

length(archivos_accidentes)
length(archivos_personas)

for (grupo in list(archivos_accidentes, archivos_personas)) {
  anios <- as.integer(substr(basename(grupo), 1, 4))
  if (length(grupo) != 7 || !setequal(anios, 2019:2025))
    stop("Debe haber exactamente un CSV por año y por base (2019–2025). Revisa las carpetas.")
}

leer_archivo <- function(archivo) {
  
  encabezado <- readLines(archivo, n = 1, warn = FALSE)
  

  n_puntos <- lengths(strsplit(encabezado, ";", fixed = TRUE))
  n_comas <- lengths(strsplit(encabezado, ",", fixed = TRUE))
  
  separador <- if (n_puntos > n_comas) ";" else ","
  
  datos <- read_delim(
    archivo,
    delim = separador,
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  )
  
  
  datos$anio_archivo <- as.integer(
    substr(basename(archivo), 1, 4)
  )
  
  return(datos)
}

accidentes <- bind_rows(
  lapply(sort(archivos_accidentes), leer_archivo)
)

personas <- bind_rows(
  lapply(sort(archivos_personas), leer_archivo)
)


dim(accidentes)
dim(personas)

table(accidentes$anio_archivo)
table(personas$anio_archivo)


names(accidentes)
names(personas)

glimpse(accidentes)
glimpse(personas)


## limpiar datos

accidentes_limpios <- accidentes %>%
  mutate(
    anio = as.integer(anio_archivo),
    mes = as.integer(Mes_any),
    dia = as.integer(Dia_mes),
    hora = as.integer(Hora_dia),
    muertos = as.integer(Numero_morts),
    heridos_graves = as.integer(Numero_lesionats_greus),
    
    fecha = as.Date(
      sprintf("%04d-%02d-%02d", anio, mes, dia)
    )
  )

nrow(accidentes_limpios)

sort(unique(accidentes_limpios$hora))

accidentes_limpios %>%
  summarise(
    total_registros = n(),
    horas_sin_datos = sum(is.na(hora)),
    fechas_sin_datos = sum(is.na(fecha)),
    gravedad_sin_datos = sum(
      is.na(muertos) | is.na(heridos_graves)
    )
  )

expedientes_repetidos <- accidentes_limpios %>%
  filter(!is.na(Numero_expedient)) %>%
  count(anio, Numero_expedient) %>%
  filter(n > 1)

nrow(expedientes_repetidos)
head(expedientes_repetidos)

## repetidos, revisar antes de quitar

accidentes_limpios$Numero_expedient <- trimws(accidentes_limpios$Numero_expedient)
expedientes_repetidos <- accidentes_limpios %>%
  filter(!is.na(Numero_expedient)) %>%
  count(anio, Numero_expedient) %>%
  filter(n > 1)

duplicados <- accidentes_limpios %>%
  semi_join(expedientes_repetidos, by = c("anio", "Numero_expedient"))

nrow(duplicados)

duplicados %>%
  distinct(anio, Numero_expedient, fecha, hora, muertos, heridos_graves) %>%
  count(anio, Numero_expedient) %>%
  filter(n > 1) -> conflictos

print(conflictos)
if (nrow(conflictos) > 0) stop("Revisar expedientes con datos distintos")

## preparar para d3

normalitza <- function(x) {
  tolower(gsub('[^a-zA-Z0-9]', '', iconv(x, to = 'ASCII//TRANSLIT')))
}
columna <- function(df, candidats, obligatoria = TRUE) {
  hits <- match(normalitza(candidats), normalitza(names(df)))
  hits <- hits[!is.na(hits)]
  hits <- unique(c(hits, which(normalitza(names(df)) %in% normalitza(candidats))))
  if (length(hits)) return(Reduce(dplyr::coalesce, lapply(hits, function(i) na_if(trimws(as.character(df[[i]])), ''))))
  if (obligatoria) stop('No es troba la columna: ', paste(candidats, collapse = ' / '))
  rep(NA_character_, nrow(df))
}
numero <- function(x) suppressWarnings(as.numeric(gsub(',', '.', trimws(as.character(x)), fixed = TRUE)))

stopifnot(setequal(unique(accidentes_limpios$anio), 2019:2025))
stopifnot(setequal(unique(personas$anio_archivo), 2019:2025))

accidentes_preparados <- accidentes_limpios %>%
  mutate(
    expediente = trimws(as.character(Numero_expedient)),
    lon = numero(columna(accidentes_limpios,
      c("Longitud_WGS84", "Longitud", "Coordenada_longitud"), FALSE)),
    lat = numero(columna(accidentes_limpios,
      c("Latitud_WGS84", "Latitud", "Coordenada_latitud"), FALSE)),
    coord_valida = !is.na(lon) & !is.na(lat) &
      between(lon, 1.98, 2.30) & between(lat, 41.28, 41.50)
  )

if (any(is.na(accidentes_preparados$expediente) |
        accidentes_preparados$expediente == "")) stop("Revisar expedientes vacíos")

coords_distintas <- accidentes_preparados %>%
  filter(coord_valida) %>%
  distinct(anio, expediente, lon, lat) %>%
  count(anio, expediente) %>%
  filter(n > 1)

if (nrow(coords_distintas) > 0) {
  print(coords_distintas)
  stop("Revisar coordenadas distintas para un mismo expediente")
}

accidentes_d3 <- accidentes_preparados %>%
  group_by(anio, expediente) %>%
  summarise(
    fecha = first(fecha),
    hora = first(hora),
    muertos = first(muertos),
    heridos_graves = first(heridos_graves),
    lon = first(lon[coord_valida], default = NA_real_),
    lat = first(lat[coord_valida], default = NA_real_),
    .groups = "drop"
  ) %>%
  mutate(
    muertos = if_else(is.finite(muertos) & muertos >= 0, muertos, NA_integer_),
    heridos_graves = if_else(is.finite(heridos_graves) & heridos_graves >= 0,
                            heridos_graves, NA_integer_),
    grave = case_when(
      muertos > 0 | heridos_graves > 0 ~ 1L,
      muertos == 0 & heridos_graves == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    dia_semana = as.integer(format(fecha, "%u"))
  ) %>%
  select(anio, fecha, hora, dia_semana, muertos, heridos_graves, grave, lon, lat)

nrow(accidentes_d3)

accidentes_d3 %>%
  group_by(anio) %>%
  summarise(n = n(), meses = n_distinct(format(fecha, "%m"), na.rm = TRUE),
            horas_invalidas = sum(is.na(hora) | !between(hora, 0, 23)),
            fechas_invalidas = sum(is.na(fecha)),
            gravedad_sin_datos = sum(is.na(grave)),
            sin_coordenadas = sum(is.na(lon) | is.na(lat)),
            .groups = "drop")

## posible gráfico 1 (?) - accidentes por hora

accidentes_hora <- accidentes_d3 %>%
  filter(
    !is.na(hora),
    between(hora, 0, 23)
  ) %>%
  count(hora, name = "total_accidentes") %>%
  arrange(hora)

print(accidentes_hora, n = 24)


ggplot(
  accidentes_hora,
  aes(x = hora, y = total_accidentes)
) +
  geom_col() +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "¿A qué hora se registran más accidentes en Barcelona?",
    subtitle = "Accidentes gestionados por la Guardia Urbana, 2019-2025",
    x = "Hora del día",
    y = "Número de accidentes",
    caption = "Fuente: Open Data BCN. Elaboración propia."
  ) +
  theme_minimal()

## personas, ver las categorías

neteja <- function(x) {
  x <- trimws(as.character(x)); ifelse(is.na(x) | x == '', 'Sense informació', x)
}
lesio_raw <- neteja(columna(personas,c('Descripcio_victimitzacio','Descripcio_lesivitat','Descripcio_gravetat')))
lesio_norm <- tolower(iconv(lesio_raw,to='ASCII//TRANSLIT'))
print(table(lesio_raw, useNA='ifany'))
rol_raw <- neteja(columna(personas,c('Descripcio_tipus_persona')))
sexe_raw <- neteja(columna(personas,c('Descripcio_sexe','Sexe')))
edat_num <- numero(columna(personas,c('Edat','Edad')))
personas_preparadas <- tibble(
  anio = as.integer(personas$anio_archivo),
  hora = numero(columna(personas, c('Hora_dia'))),
  tipus = rol_raw, sexe = sexe_raw,
  edat = case_when(
    is.na(edat_num) | edat_num < 0 | edat_num > 110 ~ 'Sense informació',
    edat_num < 18 ~ '0–17', edat_num < 30 ~ '18–29',
    edat_num < 45 ~ '30–44', edat_num < 65 ~ '45–64', TRUE ~ '65+'),
  lesio = case_when(
    grepl('^(mort|fallecid|mortal)',lesio_norm) ~ 'Mortal',
    grepl('^(ferit|lesionat|herid)[a-z ]* (greu|grave)',lesio_norm) | grepl('^(greu|grave)',lesio_norm) ~ 'Greu',
    grepl('^(ferit|lesionat|herid)[a-z ]* (lleu|leve)',lesio_norm) | grepl('^(lleu|leve)',lesio_norm) ~ 'Lleu',
    grepl('^(il.les|iles|sense lesi|sin lesi|no lesion)',lesio_norm) ~ 'Sense lesió',
    TRUE ~ 'Sense informació'))
print(tibble(original=lesio_raw, classificacio=personas_preparadas$lesio) %>% count(original,classificacio,sort=TRUE), n=Inf)
print(personas_preparadas %>% count(anio,tipus,sexe,lesio), n=Inf)

personas_d3 <- personas_preparadas %>%
  filter(!is.na(hora), hora %in% 0:23, lesio %in% c("Lleu", "Greu", "Mortal")) %>%
  count(anio, hora, tipus, sexe, edat, lesio, name = "total")

table(personas_preparadas$lesio, useNA = "ifany")
sum(personas_d3$total)

## exportar csv

carpeta_d3 <- file.path(getwd(), "TFA3_dades")
dir.create(carpeta_d3, showWarnings = FALSE)

write_csv(accidentes, file.path(carpeta_d3, "accidents_original.csv"), na = "")
write_csv(personas, file.path(carpeta_d3, "persones_original.csv"), na = "")
write_csv(accidentes_d3, file.path(carpeta_d3, "accidents_d3.csv"), na = "")
write_csv(personas_d3, file.path(carpeta_d3, "persones_d3.csv"), na = "")

list.files(carpeta_d3)
