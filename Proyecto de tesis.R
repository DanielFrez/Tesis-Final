# 00. Configuración del entorno ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Instalación y carga de paquetes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

paquete <- c(
  # Procesamiento de datos
  "dplyr",
  "tidyr",
  "readxl",
  "writexl",
  "stringi",
  "stringr",
  "stringdist",
  "lubridate",
  "purrr",
  "tibble",
  "fastDummies",
  "splitstackshape",
  
  # Visualización
  "ggplot2",
  "corrplot",
  "factoextra",
  "randomcoloR",
  "plotmo",
  "plotrix",
  
  # Análisis estadístico
  "lme4",
  "lmerTest",
  "glmmTMB",
  "reformulas",
  "emmeans",
  "pbkrtest",
  "boot",
  "effectsize",
  "DescTools",
  "lmtest",
  "sandwich",
  "car",
  "Formula",
  
  # Modelos predictivos
  "caret",
  "glmnet",
  "randomForest",
  "kernlab",
  "elasticnet",
  "pls",
  "ranger",
  "gbm",
  "Cubist",
  "earth",
  "klaR",
  
  # Análisis de agrupamiento
  "cluster",
  "fpc",
  "vegan",
  "FactoMineR",
  
  # Dependencias y procedimientos adicionales
  "pkgbuild",
  "remotes",
  "shapviz",
  "DALEX",
  "xgboost",
  "ingredients",
  "DALEXtra"
)

# Instalar los paquetes que no estén disponibles

for (pkn in paquete) {
  if (!requireNamespace(pkn, quietly = TRUE)) {
    install.packages(pkn)
  }
}

# Cargar los paquetes

for (pkn in paquete) {
  library(pkn, character.only = TRUE)
}

# Priorizar las funciones de dplyr

select <- dplyr::select
filter <- dplyr::filter

# 01. Importación de los datos ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Configuración de las rutas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Ejecutar el código desde la carpeta raíz
# del repositorio.

ruta_datos <- "datos"

ruta_encuesta <- file.path(
  ruta_datos,
  "Dato Relevante 1. Respuestas Encuesta DeterminaUSACH (anonimizado).xlsx"
)

ruta_bitacora <- file.path(
  ruta_datos,
  "Dato Relevante 2. DatosCategorizadosBitácoras.xlsx"
)

ruta_notas <- file.path(
  ruta_datos,
  "Dato Relevante 3. Cursos - Notas - 2_2023.xlsx"
)

ruta_sct <- file.path(
  ruta_datos,
  "Dato Relevante 4. Sct - Asignaturas.xlsx"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Verificación de los archivos requeridos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

archivos_requeridos <- c(
  ruta_encuesta,
  ruta_bitacora,
  ruta_notas,
  ruta_sct
)

archivos_faltantes <- archivos_requeridos[
  !file.exists(archivos_requeridos)
]

if (length(archivos_faltantes) > 0) {
  stop(
    paste(
      "No se encontraron los siguientes archivos:",
      paste(archivos_faltantes, collapse = "\n"),
      sep = "\n"
    )
  )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Lectura de los archivos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

encuesta <- read_excel(ruta_encuesta)
encuesta_original <- read_excel(ruta_encuesta)
notas <- read_excel(ruta_notas)

hojas_bitacora <- excel_sheets(ruta_bitacora)

bitacora <- lapply(
  hojas_bitacora,
  read_excel,
  path = ruta_bitacora
)

names(bitacora) <- hojas_bitacora

sct <- read_excel(ruta_sct)

# Semilla para reproducibilidad

set.seed(10403)

# Configuración metodológica de la carga académica

horas_por_sct <- 30

semanas_principal <- 17

semanas_sensibilidad <- c(15, 17, 18)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *01.1. Configuración de las rutas de salida*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Directorio principal de resultados
ruta_resultados <- "resultados"

# Directorios de almacenamiento
ruta_tablas <- file.path(ruta_resultados, "tablas")
ruta_figuras <- file.path(ruta_resultados, "figuras")
ruta_objetos <- file.path(ruta_resultados, "objetos")

# Creación automática de los directorios
directorios_salida <- c(
  ruta_tablas,
  ruta_figuras,
  ruta_objetos
)

for (directorio in directorios_salida) {
  dir.create(
    directorio,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# Verificación de los directorios
stopifnot(all(dir.exists(directorios_salida)))

# 02. Funciones auxiliares ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *02.1. Limpieza y normalización de texto*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

limpiar_texto <- function(x){
  x |>
    str_to_lower()|>
    str_trim() |>
    stri_trans_general("Latin-ASCII") |>
    str_replace_all("[[:punct:]]", "")
}

limpiar_texto_bitacora <- function(x){
  x |>
    str_to_lower()|>
    str_trim() |>
    stri_trans_general("Latin-ASCII")
}

normalizar_romanos <- function(x){
  
  reemplazos <- c(
    "viii" = "8",
    "vii"  = "7",
    "vi"   = "6",
    "v"    = "5",
    "iv"   = "4",
    "iii"  = "3",
    "ii"   = "2",
    "i"    = "1"
  )
  
  for(r in names(reemplazos)){
    x <- gsub(
      paste0("\\b", r, "\\b"),
      reemplazos[r],
      x,
      ignore.case = TRUE
    )
  }
  
  trimws(x)
}

normalizar_pi <- function(x){
  x <- gsub("\\b para ingenieria\\b", "", x, ignore.case = TRUE)
  x <- gsub("\\b  avanzado 2\\b", "", x, ignore.case = TRUE)
  x
}

normalizar_electivos <- function(x){
  x <- gsub("\\belectivo 1 \\b", "", x, ignore.case = TRUE)
  x <- gsub("\\belectivo 2 \\b", "", x, ignore.case = TRUE)
  x <- gsub("\\belectivo 3 \\b", "", x, ignore.case = TRUE)
  x <- gsub("\\belectivo 4 \\b", "", x, ignore.case = TRUE)
  x <- gsub("\\belectivo 5 \\b", "", x, ignore.case = TRUE)
  x <- gsub("\\belectivo 6 \\b", "", x, ignore.case = TRUE)
  x
}

normalizar_nivel <- function(x){
  complementos <- c(
    "semestre"  = "",
    "segundo "  = "2",
    "nivel"     = "",
    "calculo 3" = ""
  )
  
  complementosSeguidos <- c(
    "vo" = ""
  )
  
  for(r in names(complementos)){
    x <- gsub(
      paste0("\\b", r, "\\b"),
      complementos[r],
      x,
      ignore.case = TRUE
    )
  }
  for(r in names(complementosSeguidos)){
    x <- gsub(
      paste0( r, "\\b"),
      complementosSeguidos[r],
      x,
      ignore.case = TRUE
    )
  }
  trimws(x)
}

normalizar_nombres <- function(x){
  nombre_columnas <- c(
    #Nombres para carga percibida de encuesta
    "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  \\[Asignatura " = "Carga_Declarada_Encuesta ",
    "El nivel de carga académica de la asignatura fue bastante abrumadora. \\[Asignatura " = "Carga_Percibida_Encuesta ",
    "Esta asignatura tuvo una dificultad muy alta. \\[Asignatura " = "Dificultad_Percibida_Encuesta ",
    "Esta asignatura tuvo una importancia muy alta durante este semestre. \\[Asignatura " = "Importancia_Percibida_Encuesta ",
    "Esta asignatura me generó niveles de motivación muy alta durante el semestre. \\[Asignatura " = "Motivacion_Percibida_Encuesta ",
    "La dedicación a la asignatura fue proporción al rendimiento obtenido.  \\[Asignatura " = "Dedicacion_Rendimiento_Encuesta ",
    "Nivel que cursa actualmente en la carrera \\(corresponde a la asignatura de nivel mas bajo\\)" = "Nivel",
    "Expresa qué tan de acuerdo o en desacuerdo estás con las siguientes afirmaciones. \\[La carga académica de este semestre es bastante abrumadora." = "Semestre_Abrumador",
    "Expresa qué tan de acuerdo o en desacuerdo estás con las siguientes afirmaciones. \\[Considero que no tengo suficiente tiempo para completar mis tareas académicas." = "Tiempo_Insuficiente",
    "Expresa qué tan de acuerdo o en desacuerdo estás con las siguientes afirmaciones. \\[Generalmente me siento estresado/a por las tareas asignadas." = "Estres_percibido",
    #Nombre para los factores
    "\\¿Tiene alguna\\(s\\) persona\\(s\\) bajo su responsabilidad \\(cónyugue, familiar, entre otros\\)\\?" = "Factor_Responsabilidad",
    "En relación al tiempo de traslado desde y hacia la Universidad, \\¿cuánto tiempo invierte diariamente\\?" = "Factor_Viaje",
    "\\¿Tuvo, durante el semestre, problemas de salud crónicos o relevantes \\(incluye condiciones médicas y psicológicas\\) que haya\\(n\\) incidido en el desempeño y tiempo dedicado a las actividades \\(académicas, personales y laborales\\)\\?" = "Factor_Salud",
    "\\¿Cuál es su principal fuente de financiamiento de sus estudios\\?" = "Factor_Financiamiento",
    "Tipo establecimiento escolar de egreso" = "Factor_Establecimiento_Escolar",
    #Nombres para el excel Notas
    "CÓDIGO" = "ID",
    "CURSO" = "Asignatura",
    "NOTA" = "Nota"
  )
  print(length(nombre_columnas))
  for(r in names(nombre_columnas)){
    x <- gsub(
      paste0(r),
      nombre_columnas[r],
      x,
      ignore.case = TRUE
    )
  }
  print(x)
  trimws(x)
}

normalizar_asignaturas <- function(x){
  asignaturas <- c(
    "microcontroladores" = "sistemas digitales y microcontroladores",
    "biomecanica lab" = "laboratorio biomecanica",
    "ingenieria en software" = "ingenieria de software interdisciplinaria"
  )
  for (r in names(asignaturas)) {
    x <- gsub(
      paste0(r),
      asignaturas[r],
      x,
      ignore.case = TRUE
    )
  }
  trimws(x)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *02.2. Codificación de variables*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

normalizar_porcentaje <- function(x){
  porcentaje_raro <- c(
    "10 o menos" = "01"
  )
  for (r in names(porcentaje_raro)) {
    x <- gsub(
      paste0(r),
      porcentaje_raro[r],
      x,
      ignore.case = TRUE
    )
  }
  trimws(x)
}

likert <- function(x){
  escala_likert <- c(
    "muy en desacuerdo"= 1,
    "en desacuerdo" = 2,
    "ni de acuerdo ni en desacuerdo" = 3,
    "totalmente de acuerdo"= 5,
    "muy de acuerdo"= 5,
    "de acuerdo" = 4
  )
  for (r in names(escala_likert)) {
    x <- gsub(
      paste0(r),
      escala_likert[r],
      x,
      ignore.case = TRUE
    )
  }
  trimws(x)
}

avreviacion <- function(x){
  palabras <- c(
    "ingenieria" = "ing",
    "civil" = "cv",
    "computacion e informatica" = "inf",
    "informatica" = "inf",
    "ejecucion" = "ejec",
    "autofinanciamiento por ejemplo trabajo otra persona madre padre conyugue etc le financia" = "autofinanciamiento",
    "becas por ejemplo merito academico merito deportivo" = "becas",
    "si soy responsable tanto del cuidado como del apoyo financiero de unao varias personas" = "si_financiaro_cuidado",
    "si tengo unao varias personas bajo mi cuidado" = "si_cuidado",
    "si soy responsable economicamente de unao varias personas" = "si_financiaro",
    "software" = "soft"
  )
  for (r in names(palabras)) {
    x <- gsub(
      paste0(r),
      palabras[r],
      x,
      ignore.case = TRUE,
      perl = TRUE
    )
  }
  trimws(x)
}

Carreras <- function(x){
  carrera <- c(
    "doctorado" = "ingenieria civil en informatica",
    "doctorado en ciencias de la ingenieria con mencion en informatica" = "ingenieria civil en biomedica"
  )
  for (r in names(carrera)) {
    x <- gsub(
      paste0(r),
      carrera[r],
      x,
      ignore.case = TRUE
    )
  }
  trimws(x)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *02.3. Ajuste de porcentajes de dedicación*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ajustar_porcentajes <- function(x) {
  
  validos <- !is.na(x)
  
  # Si no existen datos
  if (!any(validos)) {
    return(x)
  }
  
  suma_original <- sum(x[validos])
  
  # CASO 1: ya suma 100%

  
  if (abs(suma_original - 1) < 1e-8) {
    return(x)
  }
  
  # CASO 2: intentar corregir
  # usando los valores 0.1

  es_01 <- validos & x == 0.1
  n_01 <- sum(es_01)
  
  if (n_01 > 0) {
    
    suma_fija <- sum(
      x[validos & !es_01]
    )
    
    restante <- 1 - suma_fija
    
    nuevo_01 <- restante / n_01
    
    # Si el valor imputado está entre 0 y 0.1,
    # la discrepancia puede explicarse por los 0.1
    if (nuevo_01 >= 0 && nuevo_01 <= 0.1) {
      
      x[es_01] <- nuevo_01
      print("Caso-1")
      return(x)
    }
  }
  

  # CASO 3: normalización
  # proporcional

  
  x[validos] <- x[validos] / suma_original
  print("Caso-2")
  return(x)
}

clasificar_ajuste <- function(x) {
  
  x <- x[!is.na(x)]
  
  if (length(x) == 0)
    return("Sin datos")
  
  suma <- sum(x)
  
  if (abs(suma - 1) < 1e-8)
    return("Sin ajuste")
  
  n_01 <- sum(x == 0.1)
  
  if (n_01 > 0) {
    
    suma_fija <- sum(x[x != 0.1])
    nuevo_01 <- (1 - suma_fija) / n_01
    
    if (nuevo_01 >= 0 && nuevo_01 <= 0.1)
      return("Redistribución <=10%")
  }
  
  return("Normalización proporcional")
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *02.4. Funciones para análisis estadísticos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

bland_altman_repetido <- function(datos){
  
  modelo <- lmerTest::lmer(
    Diferencia ~ 1 + (1 | ID),
    data = datos,
    REML = TRUE
  )
  
  vc <- as.data.frame(
    VarCorr(modelo)
  )
  
  var_id <- vc$vcov[
    vc$grp == "ID"
  ]
  
  var_residual <- vc$vcov[
    vc$grp == "Residual"
  ]
  
  sesgo <- fixef(modelo)[1]
  
  sd_total <- sqrt(
    var_id + var_residual
  )
  
  data.frame(
    Sesgo = sesgo,
    Varianza_ID = var_id,
    Varianza_Residual = var_residual,
    Limite_Inferior =
      sesgo - 1.96 * sd_total,
    Limite_Superior =
      sesgo + 1.96 * sd_total
  )
}

crear_tabla_coeficientes <- function(modelo) {
  
  coeficientes <- coef(summary(modelo))
  intervalos <- confint(
    modelo,
    parm = names(fixef(modelo)),
    method = "Wald"
  )
  
  data.frame(
    Variable = rownames(coeficientes),
    Beta = coeficientes[, "Estimate"],
    SE = coeficientes[, "Std. Error"],
    IC_95_Inferior = intervalos[, 1],
    IC_95_Superior = intervalos[, 2],
    P_value = coeficientes[, "Pr(>|t|)"],
    row.names = NULL
  )
}

crear_tabla_varianza <- function(modelo) {
  
  vc <- as.data.frame(
    VarCorr(modelo)
  )
  
  vc |>
    dplyr::select(
      Grupo = grp,
      Varianza = vcov,
      SD = sdcor
    )
}

calcular_icc <- function(modelo) {
  
  vc <- as.data.frame(
    VarCorr(modelo)
  )
  
  var_id <- vc$vcov[vc$grp == "ID"]
  var_asignatura <- vc$vcov[vc$grp == "Asignatura"]
  var_residual <- vc$vcov[vc$grp == "Residual"]
  
  var_total <-
    var_id +
    var_asignatura +
    var_residual
  
  data.frame(
    Componente = c(
      "Estudiante",
      "Asignatura"
    ),
    
    Varianza = c(
      var_id,
      var_asignatura
    ),
    
    ICC = c(
      var_id / var_total,
      var_asignatura / var_total
    )
  )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *02.5. Estadísticos descriptivos y valores faltantes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

media_segura <- function(x){
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

mediana_segura <- function(x){
  if(all(is.na(x))) return(NA_real_)
  median(x,na.rm = TRUE)
}

sd_segura <- function(x){
  if(sum(!is.na(x)) <= 1) return(NA_real_)
  sd(x, na.rm = TRUE)
}

min_seguro <- function(x){
  if (all(is.na(x))) return(NA_real_)
  min(x, na.rm = TRUE)
}

max_seguro <- function(x){
  if(all(is.na(x))) return(NA_real_)
  max(x, na.rm = TRUE)
}

# 03. Procesamiento de datos ====

# 03.1. Estandarización de las notas ----

#normalizar las palabras dentro del excel
columnas <- colnames(notas)[-(1:2)]
notas[columnas] <- lapply(
  notas[columnas],
  limpiar_texto
)

columnas_notas <- c(
  "NOTA 1",
  "NOTA 2",
  "NOTA 3",
  "NOTA 4",
  "NOTA 5",
  "NOTA 6"
)

columnas_cursos <- c(
  "CURSO 1",
  "CURSO 2",
  "CURSO 3",
  "CURSO 4",
  "CURSO 5",
  "CURSO 6"
)
#normalizar las asignatures de los estudiantes
for (col in columnas_cursos) {
  notas[[col]] <- normalizar_romanos(notas[[col]])
  notas[[col]] <- normalizar_pi(notas[[col]])
  notas[[col]] <- normalizar_electivos(notas[[col]])
}

#transformar nota en numerico
for (col in columnas_notas) {
  notas[[col]] <- as.numeric(
    sub(
      "^([0-9])", "\\1.", as.character(notas[[col]])
      )
    )
}
listaAsignaturas <- c(unique(notas$`CURSO 1`), unique(notas$`CURSO 2`), unique(notas$`CURSO 3`), unique(notas$`CURSO 4`), unique(notas$`CURSO 5`), unique(notas$`CURSO 6`))
listaAsignaturas <- listaAsignaturas[listaAsignaturas != ""]
listaAsignaturas <- unique(listaAsignaturas)


# 03.2. Estandarización de los SCT ----

# Normlaizar los nombres de los datos dentro del documento de sct
for (col in names(sct)) {
  sct[[col]] <- normalizar_romanos(sct[[col]])
  sct[[col]] <- limpiar_texto_bitacora(sct[[col]])
}


# Transformar los datos obtenidos a datos numericos
sct$Carga_academica_efectiva <- as.integer(sct$Carga_academica_efectiva)


# Conversión de créditos SCT a horas cronológicas semanales.
# Se consideran 30 horas por crédito y 18 semanas
# para el escenario principal de la investigación.
#
# La variable Carga_academica_efectiva conserva su
# denominación original en el código, pero corresponde
# a la carga académica estimada mediante SCT.
sct_HoraSemnas <- sct |>
  mutate(
    Carga_academica_efectiva =
      Carga_academica_efectiva *
      horas_por_sct / semanas_principal
  )


# 03.3. Estandarización de la encuesta ----

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.1. Limpieza inicial y eliminación de duplicados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Estandarización de letras especiales, capitilación, espacios faltantes.
columnas <- colnames(encuesta)[-(1:3)]
encuesta[columnas] <- lapply(encuesta[columnas], limpiar_texto)

#eliminación de respuestas dobles
#dejando la respuesta más reciente
encuesta <- encuesta %>%
  group_by(`Dirección de correo electrónico`) %>%
  slice_max(order_by = `Marca temporal`, n=1, with_ties = FALSE) %>%
  ungroup()

encuesta$`Nivel que cursa actualmente en la carrera (corresponde a la asignatura de nivel mas bajo)` <- 
  normalizar_nivel(encuesta$`Nivel que cursa actualmente en la carrera (corresponde a la asignatura de nivel mas bajo)`)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.2. Normalización de variables*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Columnas que se quieren estandarizar
columnas_declarada <- c(
  "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura 1]",
  "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura 2]",
  "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura 3]",
  "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura 4]",
  "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura 5]",
  "Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura 6]"
)

columnas_asignaturas <- c(
  "Asignatura 1",
  "Asignatura 2",
  "Asignatura 3",
  "Asignatura 1",
  "Asignatura 4",
  "Asignatura 5",
  "Asignatura 6",
  "¿A qué asignatura has dedicado más tiempo durante este semestre?",
  "¿A qué asignatura(s) le dedicó menos tiempo?"
)

columnas_likert <- c(
  "Carga_Percibida_Encuesta",
  "Dificultad_Percibida_Encuesta",
  "Importancia_Percibida_Encuesta",
  "Motivacion_Percibida_Encuesta",
  "Dedicacion_Rendimiento_Encuesta"
)

#inicio del proceso de igualar nombres con notas
#estandarizar numeros y nombres de asignaturas
for (col in columnas_asignaturas) {
  encuesta[[col]] <- normalizar_romanos(encuesta[[col]])
  encuesta[[col]] <- normalizar_asignaturas(encuesta[[col]])
}

#Estandarizar los numeros obtenidos en porcentajes.
for (col in columnas_declarada) {
  encuesta[[col]] <- normalizar_porcentaje(encuesta[[col]])
  encuesta[[col]] <- as.integer(encuesta[[col]]) / 10
}

#Se esta agrupando todas las asignaturas dentro de las respuestas
asignaturas_encuesta <- c()
for (asignatura in columnas_asignaturas) {
  asignaturas_encuesta <- unique(c(asignaturas_encuesta, unique(unlist(encuesta[asignatura]))))
  asignaturas_encuesta <- asignaturas_encuesta[!is.na(asignaturas_encuesta)]
}


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.3. Homologación de carreras y nombres de variables*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#CARRERA
# debido a la dificultad de encontrar un patron para normalizar las carreras
# se estandarizara a mano
encuesta <- encuesta %>%
  mutate(
    Carrera = case_when(
      Carrera %in% c("civil biomedica","ing civil biomedica","ingenieria civil biomedica","ingenieria civil en biomedica")~ "ingenieria civil en biomedica",
      Carrera %in% c("ejecuccion en minas","ingenieria ejecucion en minas")~ "ingenieria ejecucion en minas",
      Carrera %in% c("civil en informatica","civil informatica","ing civil informatica","ing civil en informatica","ingenieria civil en informatica","ingenieria civil informatica","ingenieria civil informatica 1463","ingenieria en informatica")~ "ingenieria civil en informatica",
      TRUE ~ Carrera
    )
  )

#Estandarización de los nombres de las columnas de la tabla
names(encuesta) <- normalizar_nombres(names(encuesta))
names(encuesta) <- trimws(names(encuesta))

names(encuesta) <- gsub( "\\]", "", names(encuesta) )
names(encuesta) <- gsub( "?", "", names(encuesta) )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.4. Exclusión de estudiantes de posgrado*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

carreras_eliminar <- c(
  "magister en ingenieria informatica",
  "doctorado",
  "doctorado en ciencias de la ingenieria con mencion en informatica"
)

encuesta <- encuesta |>
  filter(!Carrera %in% carreras_eliminar)

# Copia de seguridad antigua
encuesta_procesada <- encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.5. Construcción del diccionario de asignaturas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

diccionario <- list()

for (carrera in unique(encuesta$Carrera)) {
  
  columnas_asignaturas <- paste0("Asignatura ", 1:6)
  
  asignaturas_carrera <- encuesta |>
    dplyr::filter(Carrera == carrera) |>
    dplyr::select(dplyr::all_of(columnas_asignaturas)) |>
    unlist(use.names = FALSE) |>
    unique() |>
    na.omit()
  
  asignatura_sct <- sct |>
    dplyr::filter(Carrera == carrera) |>
    dplyr::pull(Asignatura)
  
  if(length(asignaturas_carrera) == 0 || length(asignatura_sct) == 0)
    next
  
  porcentaje <- stringdistmatrix(
    asignaturas_carrera,
    asignatura_sct,
    method = "jw"
  )
  
  mejor <- apply(porcentaje, 1, which.min)
  
  dic <- data.frame(
    Carrera = rep(carrera, length(asignaturas_carrera)),
    Asignatura_mal = asignaturas_carrera,
    Asignatura = asignatura_sct[mejor],
    Distancia = porcentaje[cbind(seq_along(mejor), mejor)],
    row.names = NULL
  )
  
  diccionario[[carrera]] <- dic
}

# Consolidación del diccionario de asignaturas
diccionario <- dplyr::bind_rows(diccionario)

# Revisión del diccionario
nrow(diccionario)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.6. Revisión y corrección manual*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ids_revision <- c(
  "ICBBI1120",
  "IEMME1102",
  "ICBBI1145",
  "ICBBI1149"
)

encuesta_procesada |>
  dplyr::filter(ID %in% ids_revision) |>
  dplyr::select(
    ID,
    starts_with("Asignatura")
  )

# Diccionario Manual
diccionario_manual_encuesta <- data.frame(
  ID = c(
    "IEMME1102",
    "ICBBI1145"
  ),
  Asignatura_mal = c(
    "fundamentos de la programacion",
    "biomecanica"
  ),
  Asignatura_correcta = c(
    "fundamentos de computacion y programacion",
    "laboratorio biomecanica"
  )
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.7. Aplicación del diccionario*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

dic_automatico <- setNames(
  diccionario$Asignatura,
  paste(
    diccionario$Carrera,
    diccionario$Asignatura_mal,
    sep = "|"
  )
)

dic_manual <- setNames(
  diccionario_manual_encuesta$Asignatura_correcta,
  paste(
    diccionario_manual_encuesta$ID,
    diccionario_manual_encuesta$Asignatura_mal,
    sep = "|"
  )
)

for(col in columnas_asignaturas){
  
  asignatura_original <- encuesta[[col]]
  
  llave_automatica <- paste(
    encuesta$Carrera,
    asignatura_original,
    sep = "|"
  )
  
  llave_manual <- paste(
    encuesta$ID,
    asignatura_original,
    sep = "|"
  )
  
  asignatura_corregida <- ifelse(
    llave_automatica %in% names(dic_automatico),
    dic_automatico[llave_automatica],
    asignatura_original
  )
  
  asignatura_corregida <- ifelse(
    llave_manual %in% names(dic_manual),
    dic_manual[llave_manual],
    asignatura_corregida
  )
  
  encuesta[[col]] <- asignatura_corregida
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.8. Verificación de la muestra*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Cantidad de estudiantes incluidos en la muestra
nrow(encuesta)

# Distribución de estudiantes según carrera
encuesta |>
  dplyr::count(Carrera, sort = TRUE)

# Verificación de la exclusión de estudiantes de posgrado
stopifnot(
  !any(encuesta$Carrera %in% carreras_eliminar)
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.9. Ajuste de porcentajes de dedicación*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# Estandarizar los porcentaje de horas a horas/semana
# por creditos SCT
columnas_declarada <- c(
  "Carga_Declarada_Encuesta 1",
  "Carga_Declarada_Encuesta 2",
  "Carga_Declarada_Encuesta 3",
  "Carga_Declarada_Encuesta 4",
  "Carga_Declarada_Encuesta 5",
  "Carga_Declarada_Encuesta 6"
  )

# Revisión de los porcentajes
tabla_revision_porcentajes <- encuesta |>
  dplyr::select( ID, all_of(columnas_declarada))

tabla_revision_porcentajes$Suma_Porcentaje <- rowSums( tabla_revision_porcentajes[columnas_declarada], na.rm = TRUE )

tabla_revision_inconsistentes <- tabla_revision_porcentajes |>
  filter(Suma_Porcentaje != 1)

encuesta[columnas_declarada] <- t(
  apply(
    encuesta[columnas_declarada],
    1,
    ajustar_porcentajes
  )
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.10. Conversión a horas semanales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# Diccionarios de SCT
diccionario_sct <- setNames( sct$Carga_academica_efectiva, paste(sct$Carrera, sct$Asignatura, sep = "|") )

for (i in 1:nrow(encuesta)) {
  sct_asignaturas <- sapply(1:6, function(j){
    key <- paste(
      encuesta$Carrera[i],
      encuesta[[paste0("Asignatura ", j)]][i],
      sep = "|"
    )
    diccionario_sct[key]
  })
  total_sct <- sum(sct_asignaturas, na.rm = TRUE)
  horas_semana <- total_sct *
    horas_por_sct / semanas_principal
  
  for(j in 1:6){
    paste0("Fila = ", i,"/", "asignatura = ", j)
    encuesta[[paste0("Carga_Declarada_Encuesta ", j)]][i] <- encuesta[[paste0("Carga_Declarada_Encuesta ", j)]][i] * horas_semana
  }
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.3.11. Verificación de la carga declarada*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

columnas_carga_encuesta <- paste0("Carga_Declarada_Encuesta ", 1:6)

revision_totales <- encuesta |>
  dplyr::mutate(
    Total_Encuesta = rowSums(
      dplyr::across(all_of(columnas_carga_encuesta)),
      na.rm = TRUE
    )
  )

revision_totales |>
  dplyr::select(
    ID,
    Total_Encuesta
  )

revision_sct <- data.frame()

for (i in 1:nrow(encuesta)) {
  
  sct_asignaturas <- sapply(1:6, function(j){
    
    key <- paste(
      encuesta$Carrera[i],
      encuesta[[paste0("Asignatura ", j)]][i],
      sep = "|"
    )
    
    diccionario_sct[key]
  })
  
  revision_sct <- rbind(
    revision_sct,
    data.frame(
      ID = encuesta$ID[i],
      SCT_Total = sum(sct_asignaturas, na.rm = TRUE),
      Horas_SCT_Semana =
        sum(sct_asignaturas, na.rm = TRUE) *
        horas_por_sct / semanas_principal
    )
  )
}

revision_totales$Horas_SCT_Semana <- revision_sct$Horas_SCT_Semana

revision_totales |>
  dplyr::mutate( Diferencia = Total_Encuesta - Horas_SCT_Semana ) |>
  dplyr::select( ID, Total_Encuesta, Horas_SCT_Semana, Diferencia )

revision_totales |>
  dplyr::summarise(
    Media_Total_Encuesta =
      mean(Total_Encuesta, na.rm = TRUE),
    
    Media_Total_SCT =
      mean(Horas_SCT_Semana, na.rm = TRUE),
    
    Media_Diferencia =
      mean(
        Total_Encuesta - Horas_SCT_Semana,
        na.rm = TRUE
      ),
    
    Max_Diferencia =
      max(
        abs(
          Total_Encuesta - Horas_SCT_Semana
        ),
        na.rm = TRUE
      )
  )

# 03.4. Estandarización de la bitácora ----

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.4.1. Eliminación de columnas adicionales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Eliminación de la columna ...9
for (i in 2:length(bitacora)) {
  if("...9" %in% names(bitacora[[i]])){
    bitacora[[i]]$...9 <- NULL
  }
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.4.2. Normalización de texto*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estandarización de la escritura de los registros
for (i in 2:length(bitacora)) {
  columnas <- colnames(bitacora[[i]][-(1)])
  bitacora[[i]][columnas] <- lapply(
    bitacora[[i]][columnas],
    limpiar_texto_bitacora
  )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.4.3. Identificación de subcategorías múltiples*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Determinación de la cantidad máxima de subcategorías
# presentes en los registros de bitácora
max_columna <- 0
for(i in 2:length(bitacora)){
  n <- max(lengths(strsplit(bitacora[[i]]$subcategoría, ";", fixed = TRUE)), na.rm = TRUE)
  if(n > max_columna){
    max_columna <- n
  }
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *03.4.4. Separación y normalización de subcategorías*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Separación de las subcategorías múltiples y
# normalización del texto resultante
for (i in 2:length(bitacora)) {
  bitacora[[i]] <- bitacora[[i]] %>%
    separate(
      subcategoría,
      into = paste0("subcategoría ", seq_len(max_columna)),
      sep = ";",
      fill = "right"
    )
  columnas <- colnames(bitacora[[i]][-(1)])
  bitacora[[i]][columnas] <- lapply(
    bitacora[[i]][columnas],
    limpiar_texto
  )
}


# 04. Integración de datos ====


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.1. Construcción de la tabla de calificaciones*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_complementarios <- c(
  "CÓDIGO"
)
tabla_notas <- notas %>%
  select(
    all_of(datos_complementarios),
    matches("^CURSO [1-6]$"),
    matches("^NOTA [1-6]$")
  ) %>%
  pivot_longer(
    cols = -all_of(datos_complementarios),
    names_to = c(".value", "n"),
    names_pattern = "(.+) ([1-6]+)"
  ) %>%
  select(-n)

names(tabla_notas) <- normalizar_nombres(names(tabla_notas))

tabla_notas <- tabla_notas %>%
  filter(!(Asignatura == ""))



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.2. Construcción de la tabla de encuesta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_complementarios <- c(
  "ID",
  "Carrera",
  "Nivel"
)
tabla_encuesta <- encuesta %>%
  select(
    all_of(datos_complementarios),
    matches("^Asignatura [1-6]$"),
    matches("Carga_Declarada_Encuesta [1-6]$"),
    matches("Carga_Percibida_Encuesta [1-6]$"),
  ) %>%
  pivot_longer(
    cols = -all_of(datos_complementarios),
    names_to = c(".value", "n"),
    names_pattern = "(.+) ([1-6]+)"
  ) %>%
  select(-n)
tabla_encuesta <- tabla_encuesta %>%
  filter(!is.na(Asignatura))



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.3. Construcción de la tabla de factores externos y perceptivos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_complementarios <- c(
  "ID",
  "Carrera",
  "Nivel",
  "Factor_Responsabilidad",
  "Factor_Viaje",
  "Factor_Salud",
  "Factor_Financiamiento",
  "Factor_Establecimiento_Escolar",
  "Semestre_Abrumador",
  "Tiempo_Insuficiente",
  "Estres_percibido"
)

tabla_factores <- encuesta %>%
  select(
    all_of(datos_complementarios),
    matches("^Asignatura [1-6]$"),
    matches("Dificultad_Percibida_Encuesta [1-6]$"),
    matches("Importancia_Percibida_Encuesta [1-6]$"),
    matches("Motivacion_Percibida_Encuesta [1-6]$"),
    matches("Dedicacion_Rendimiento_Encuesta [1-6]$")
  ) %>%
  pivot_longer(
    cols = -all_of(datos_complementarios),
    names_to = c(".value", "n"),
    names_pattern = "(.+) ([1-6]+)"
  ) %>% 
  select(-n)

orden_inicial <- c("ID", "Carrera", "Asignatura", "Nivel")
tabla_factores <- tabla_factores[, c(orden_inicial, setdiff(names(tabla_factores), orden_inicial))]

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.4. Verificación de correspondencias entre encuesta y notas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

asignaturas_encuesta <- encuesta |>
  dplyr::select(
    ID,
    starts_with("Asignatura ")
  ) |>
  tidyr::pivot_longer(
    cols = -ID,
    values_to = "Asignatura"
  ) |>
  dplyr::select(ID, Asignatura) |>
  dplyr::filter(
    !is.na(Asignatura),
    Asignatura != ""
  ) |>
  dplyr::distinct()


asignaturas_notas <- notas |>
  dplyr::filter(CÓDIGO %in% encuesta$ID) |>
  dplyr::select(
    ID = CÓDIGO,
    starts_with("CURSO")
  ) |>
  tidyr::pivot_longer(
    cols = -ID,
    values_to = "Asignatura"
  ) |>
  dplyr::select(ID, Asignatura) |>
  dplyr::filter(
    !is.na(Asignatura),
    Asignatura != ""
  ) |>
  dplyr::distinct()

# Revisar los resultados de la agrupación
solo_encuesta <- asignaturas_encuesta |>
  dplyr::anti_join(
    asignaturas_notas,
    by = c("ID", "Asignatura")
  )


solo_notas <- asignaturas_notas |>
  dplyr::anti_join(
    asignaturas_encuesta,
    by = c("ID", "Asignatura")
  )


ids_con_diferencias <- union(
  solo_encuesta$ID,
  solo_notas$ID
)

asignaturas_encuesta
asignaturas_notas

nrow(solo_encuesta)
nrow(solo_notas)

solo_encuesta
solo_notas


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.5. Inicialización de las tablas de bitácora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_bitacora <- data.frame(
  ID = character(),
  Asignatura = character(),
  Semanas_Registradas = numeric(),
  Horas_Totales = numeric(),
  Carga_Declarada_Bitacora = numeric())
semanas_estudiante <- data.frame(
  ID = character(),
  Asignatura = character(), 
  Semanas = numeric())
diccionario_bitacora_completo <- data.frame()
casos_raros_bitacora_completo <- data.frame()
casos_raros_bitacora <- c()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.6. Diccionarios de corrección y exclusión manual*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Correspondencias revisadas manualmente a partir de
# las asignaturas registradas en la base de calificaciones.
#
# Se distinguen las correspondencias corregidas y aquellas
# que no pudieron justificarse y deben ser descartadas.


diccionario_manual_bitacora  <- data.frame(
  ID = c(
    "ICBBI1129",
    "ICBBI1143",
    "ICBBI1145",
    "ICBBI1151",
    "ICIBD1104",
    "IEIBD1112"
  ),
  Asignatura_mal = c(
    rep("biomecanica", 4),
    "metodos numericos",
    "estructura de datos"
  ),
  Asignatura_correcta = c(
    rep("laboratorio biomecanica", 4),
    "ecuaciones diferenciales y metodos numericos",
    "analisis de algoritmos y estructura de datos"
  )
)

diccionario_descartes_bitacora <- data.frame(
  ID = c(
    "ICBBI1121",
    "ICBBI1122",
    "ICBBI1124",
    "ICBBI1142",
    "ICBBI1149"
  ),
  Asignatura_mal = rep(
    "biomecanica",
    5
  )
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.7. Homologación y cálculo de la carga declarada mediante bitácora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

bitacora_procesada <- bitacora

# Formación de la tabla Bitácora
for (i in 2:length(bitacora_procesada)) {

  #' *Selección de categorías*
  
  bitacora_procesada[[i]][["subcategoría 1"]] <- normalizar_romanos(bitacora_procesada[[i]][["subcategoría 1"]])
  bitacora_procesada[[i]][["subcategoría 2"]] <- normalizar_romanos(bitacora_procesada[[i]][["subcategoría 2"]])
  bitacora_procesada[[i]] <- bitacora_procesada[[i]][grepl("tiempo de estudio autonomo|asistencia a clases", bitacora_procesada[[i]]$categorización), ]
  
  #' *División de categorías dobles*
  nombres_subcategoria <- c(unique(bitacora_procesada[[i]]$`subcategoría 1`), unique(bitacora_procesada[[i]]$`subcategoría 2`))
  nombres_subcategoria <- nombres_subcategoria[!is.na(nombres_subcategoria)]
  
  if(length(nombres_subcategoria) != 0){

    #' *Revisión del estudiante*
    
    id_estudiante <- names(bitacora_procesada)[i]
    if (!id_estudiante %in% encuesta$ID) next

    #' *Diccionario*
    
    asignaturas_estudiante <- notas |>
      dplyr::filter(CÓDIGO == id_estudiante) |>
      dplyr::select(starts_with("CURSO")) |>
      unlist(use.names = FALSE) |>
      unique() |>
      na.omit()
    
    asignaturas_estudiante <- asignaturas_estudiante[asignaturas_estudiante != ""]
    
    if(length(asignaturas_estudiante) == 0) next

    
    porcentaje <- stringdistmatrix( nombres_subcategoria, asignaturas_estudiante, method = "jw" )
    rownames(porcentaje) <- nombres_subcategoria
    colnames(porcentaje) <- asignaturas_estudiante
    mejor <- apply(porcentaje, 1, which.min)
    
    
    diccionario_bitacora <- data.frame( Asignatura_mal = rownames(porcentaje), Asignatura = colnames(porcentaje)[mejor], Distancia = porcentaje[cbind(seq_len(nrow(porcentaje)), mejor)] )
    diccionario_bitacora <- diccionario_bitacora |> dplyr::mutate(ID = id_estudiante)
    
    # Agregar la correción manual
    diccionario_bitacora <- diccionario_bitacora |>
      dplyr::left_join(
        diccionario_manual_bitacora,
        by = c("ID", "Asignatura_mal")
      ) |>
      dplyr::mutate(
        Correccion_Manual = !is.na(Asignatura_correcta),
        Asignatura = dplyr::coalesce( Asignatura_correcta, Asignatura ) )
    
    # Eliminar casos manualmente
    diccionario_bitacora <- diccionario_bitacora |>
      dplyr::left_join(
        diccionario_descartes_bitacora |>
          dplyr::mutate(Descartar = TRUE),
        by = c("ID", "Asignatura_mal")
      ) |>
      dplyr::mutate(
        Descartar = dplyr::coalesce( Descartar, FALSE ) )
    
    casos_raros_bitacora <- diccionario_bitacora |>
      dplyr::filter( Descartar | (Distancia > 0.30 & !Correccion_Manual ))
    diccionario_bitacora <- diccionario_bitacora |>
      dplyr::filter( !Descartar & (Distancia <= 0.30 | Correccion_Manual ))
    
    
    diccionario_bitacora_completo <- dplyr::bind_rows( diccionario_bitacora_completo, diccionario_bitacora )
    casos_raros_bitacora_completo <- dplyr::bind_rows( casos_raros_bitacora_completo, casos_raros_bitacora )

    
    dic2 <- setNames( diccionario_bitacora$Asignatura, diccionario_bitacora$Asignatura_mal)
    
    # Si encuentra un nombre malo, lo corrige
    
    bitacora_procesada[[i]][["subcategoría 1"]] <- ifelse(
      bitacora_procesada[[i]][["subcategoría 1"]] %in% names(dic2),
      dic2[bitacora_procesada[[i]][["subcategoría 1"]]],
      bitacora_procesada[[i]][["subcategoría 1"]]
    )
    bitacora_procesada[[i]][["subcategoría 2"]] <- ifelse(
      bitacora_procesada[[i]][["subcategoría 2"]] %in% names(dic2),
      dic2[bitacora_procesada[[i]][["subcategoría 2"]]],
      bitacora_procesada[[i]][["subcategoría 2"]]
    )
    
    # Busca las ocurrencias
    ocurrencias <- table(
      factor(bitacora_procesada[[i]]$`subcategoría 1`,
             levels = listaAsignaturas)
    ) 
    ocurrencias <- ocurrencias[ocurrencias > 0]
    
    ocurrencias2 <- table(
      factor(bitacora_procesada[[i]]$`subcategoría 2`,
             levels = listaAsignaturas,
             exclude = )
    )
    ocurrencias2 <- ocurrencias2[ocurrencias2 > 0]
    
    ocurrencias_unidas <- unique(c(names(ocurrencias), names(ocurrencias2)))
    
    if(length(ocurrencias_unidas) > 0){
      for(asg in ocurrencias_unidas){
        # 1. Registros de esta asignatura
        datos_asignatura <- bitacora_procesada[[i]] |>
          dplyr::filter(
            `subcategoría 1` == asg |
              `subcategoría 2` == asg
          )
        
        # 2. Convertir las fechas
        fechas <- as.Date( datos_asignatura$fecha, format = "%Y%m%d")
        fechas <- fechas[!is.na(fechas)]
        
        # Si no existen fechas válidas
        if(length(fechas) == 0){next}
        
        # 3. Calcular semanas registradas
        semanas_con_registro <- length(
          unique(
            lubridate::floor_date(
              fechas,
              unit = "week"
            )
          )
        )
        
        # Evitar una eventual división por 0
        if(semanas_con_registro == 0){next}
        
        # 4. Contar ocurrencias
        n_subcategoria1 <- sum( bitacora_procesada[[i]]$`subcategoría 1` == asg, na.rm = TRUE)
        n_subcategoria2 <- sum( bitacora_procesada[[i]]$`subcategoría 2` == asg, na.rm = TRUE)
        ocurrencias_totales <- n_subcategoria1 + n_subcategoria2
        
        # 5. Transformar a horas
        horas_totales <- ocurrencias_totales * 15 / 60
        
        # 6. Calcular horas por semana
        horas_semana <- horas_totales / semanas_con_registro 
        
        # 7. Guardar resultado
        fila <- data.frame(
          ID = names(bitacora_procesada)[i],
          Asignatura = asg,
          Semanas_Registradas = semanas_con_registro ,
          Horas_Totales = horas_totales,
          Carga_Declarada_Bitacora = horas_semana,
          row.names = NULL
        )
        tabla_bitacora <- dplyr::bind_rows(
          tabla_bitacora,
          fila
        )
      }
    }
  }
}
tabla_bitacora <- tabla_bitacora |>
  dplyr::filter(Carga_Declarada_Bitacora > 0)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.8. Revisión de correspondencias aceptadas y rechazadas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

revision_aceptados <- diccionario_bitacora_completo |>
  dplyr::filter(Distancia > 0) |>
  dplyr::distinct(
    Asignatura_mal,
    Asignatura,
    Distancia
  ) |>
  dplyr::arrange(desc(Distancia))

revision_rechazados <- casos_raros_bitacora_completo |>
  dplyr::distinct(
    Asignatura_mal,
    Asignatura,
    Distancia
  ) |>
  dplyr::arrange(desc(Distancia))

nrow(diccionario_bitacora_completo)
nrow(casos_raros_bitacora_completo)

revision_aceptados
revision_rechazados

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.9. Exclusión de correspondencias rechazadas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Asignaturas que se van a descartar
asignaturas_descartadas <- casos_raros_bitacora_completo |>
  dplyr::filter(Descartar == TRUE) |>
  dplyr::select(ID, Asignatura_mal) |>
  dplyr::distinct()

# Eliminación de las asignaturas descartadas
tabla_bitacora <- tabla_bitacora |>
  dplyr::anti_join(
    asignaturas_descartadas,
    by = c(
      "ID" = "ID",
      "Asignatura" = "Asignatura_mal"
    )
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.10. Verificación de las correcciones manuales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ids_biomecanica <- diccionario_bitacora_completo |>
  filter(Asignatura_mal == "biomecanica") |>
  pull(ID) |>
  unique()

notas |>
  filter(CÓDIGO %in% ids_biomecanica) |>
  select(CÓDIGO, starts_with("CURSO")) |>
  arrange(CÓDIGO)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.11. Revisión de correspondencias ambiguas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

casos_academicos_ambiguos  <- casos_raros_bitacora_completo |>
  dplyr::filter(
    Asignatura_mal %in% c(
      "formacion integral",
      "metodos numericos",
      "estructura de datos",
      "arquitectura de computadores",
      "biomecanica es englobado x otro ramo",
      "biomedica"
    )
  ) |>
  dplyr::distinct(
    ID,
    Asignatura_mal,
    Asignatura,
    Distancia
  )

# Revisar los casos en Notas

ids_rechazados <- casos_academicos_ambiguos$ID

notas |>
  dplyr::filter(CÓDIGO %in% ids_rechazados) |>
  dplyr::select(CÓDIGO, starts_with("CURSO")) |>
  dplyr::arrange(CÓDIGO)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.12. Construcción de la base de datos integrada*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Integración de las fuentes de información utilizando
# como unidad de análisis la relación Estudiante--Asignatura.
#
# La encuesta constituye la base de referencia para
# incorporar las calificaciones, la carga declarada
# mediante bitácora y la carga estimada mediante SCT.

tabla_descriptiva <- left_join(
  tabla_encuesta,
  tabla_notas,
  by = c("ID", "Asignatura")
)

tabla_descriptiva <- left_join(
  tabla_descriptiva,
  tabla_bitacora,
  by = c("ID", "Asignatura")
)

tabla_descriptiva <- left_join(
  tabla_descriptiva,
  sct_HoraSemnas,
  by = c("Carrera", "Asignatura")
)

# Orden de las primeras tablas
tabla_descriptiva[["Carga_Percibida_Encuesta"]] <- as.numeric(likert(tabla_descriptiva[["Carga_Percibida_Encuesta"]]))

# Reorganización de los valores
primeras <- c("ID", "Carrera", "Asignatura", "Nivel", "Carga_academica_efectiva", "TEL", "Carga_Declarada_Encuesta", "Carga_Declarada_Bitacora")
tabla_descriptiva <- tabla_descriptiva[, c(primeras, setdiff(names(tabla_descriptiva), primeras))]

# Revisión de los estudiantes y Asignaturas
columnas_asignaturas <- paste0("Asignatura ", 1:6)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.13. Verificación de la base de datos integrada*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

revision_asignaturas <- encuesta |>
  dplyr::rowwise() |>
  dplyr::mutate(
    Cantidad_Asignaturas_Encuesta = sum(
      !is.na(c_across(all_of(columnas_asignaturas))) &
        c_across(all_of(columnas_asignaturas)) != ""
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::select(
    ID,
    Cantidad_Asignaturas_Encuesta
  )

cantidad_filas <- tabla_descriptiva |>
  dplyr::count(
    ID,
    name = "Cantidad_Filas_Descriptiva"
  )

revision_final <- revision_asignaturas |>
  dplyr::left_join(
    cantidad_filas,
    by = "ID"
  ) |>
  dplyr::mutate(
    Diferencia =
      Cantidad_Asignaturas_Encuesta -
      Cantidad_Filas_Descriptiva
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *04.14. Comprobación de la integridad de la base*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Identificación de combinaciones duplicadas
duplicados_base_integrada <- tabla_descriptiva |>
  dplyr::count(ID, Asignatura, name = "N") |>
  dplyr::filter(N > 1)

print(duplicados_base_integrada)

# Verificación de la unidad de análisis
stopifnot(nrow(duplicados_base_integrada) == 0)

# Resumen de la base integrada
resumen_base_integrada <- tabla_descriptiva |>
  dplyr::summarise(
    N_Estudiantes = dplyr::n_distinct(ID),
    N_Observaciones = dplyr::n(),
    N_SCT = sum(!is.na(Carga_academica_efectiva)),
    N_Encuesta = sum(!is.na(Carga_Declarada_Encuesta)),
    N_Bitacora = sum(!is.na(Carga_Declarada_Bitacora)),
    N_Percibida = sum(!is.na(Carga_Percibida_Encuesta)),
    N_Estudiantes_Bitacora = dplyr::n_distinct(
      ID[!is.na(Carga_Declarada_Bitacora)]
    )
  )

print(resumen_base_integrada)

# 05. Análisis correlacional ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *05.1. Definición de las variables de carga académica*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

variables_cor <- c(
  "Carga_academica_efectiva",
  "Carga_Declarada_Encuesta",
  "Carga_Declarada_Bitacora",
  "Carga_Percibida_Encuesta"
)

nombres_grafico <- c(
  "Carga_academica_efectiva" = "Carga estimada SCT",
  "Carga_Declarada_Encuesta" = "Declarada encuesta",
  "Carga_Declarada_Bitacora" = "Declarada bitácora",
  "Carga_Percibida_Encuesta" = "Percibida"
)

nombres_bonitos <- c(
  "Carga_academica_efectiva" = "Carga estimada SCT",
  "Carga_Declarada_Encuesta" = "Carga declarada encuesta",
  "Carga_Declarada_Bitacora" = "Carga declarada bitácora",
  "Carga_Percibida_Encuesta" = "Carga percibida"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *05.2. Correlaciones con bootstrap por estudiante*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estimación de las correlaciones entre las medidas
# de carga académica y sus intervalos de confianza,
# mediante remuestreo agrupado por estudiante.

crear_matriz <- function(resultados, metodo, variables){
  
  datos <- resultados |>
    dplyr::filter(Metodo == metodo)
  
  matriz <- matrix(
    NA_real_,
    nrow = length(variables),
    ncol = length(variables),
    dimnames = list(variables, variables)
  )
  
  diag(matriz) <- 1
  
  for(i in seq_len(nrow(datos))){
    
    v1 <- datos$Variable_1[i]
    v2 <- datos$Variable_2[i]
    r  <- datos$Coeficiente[i]
    
    matriz[v1, v2] <- r
    matriz[v2, v1] <- r
  }
  
  matriz
}

cor_boot_id <- function( datos, var1, var2, metodo = "spearman", id = "ID", R = 2000 ){
  
  set.seed(10403)
  
  datos <- datos |>
    dplyr::select(
      dplyr::all_of(c(id, var1, var2))
    ) |>
    tidyr::drop_na()
  
  ids <- unique(datos[[id]])
  
  # Correlación observada
  estimacion <- cor(
    datos[[var1]],
    datos[[var2]],
    method = metodo
  )
  
  # Bootstrap por estudiante
  bootstrap_cor <- function(ids_originales, indices){
    
    ids_muestra <- ids_originales[indices]
    
    muestra <- lapply(
      seq_along(ids_muestra),
      function(j){
        
        temp <- datos[
          datos[[id]] == ids_muestra[j],
        ]
        
        # Cada repetición del estudiante se trata como
        # una nueva unidad dentro de la muestra bootstrap
        temp$ID_boot <- j
        
        temp
      }
    ) |>
      dplyr::bind_rows()
    
    cor(
      muestra[[var1]],
      muestra[[var2]],
      method = metodo,
      use = "complete.obs"
    )
  }
  
  boot_resultado <- boot::boot(
    data = ids,
    statistic = bootstrap_cor,
    R = R
  )
  
  ic <- boot::boot.ci(
    boot_resultado,
    type = "perc"
  )
  
  data.frame(
    Variable_1 = var1,
    Variable_2 = var2,
    Metodo = metodo,
    N_Observaciones = nrow(datos),
    N_Estudiantes = dplyr::n_distinct(datos[[id]]),
    Coeficiente = estimacion,
    IC_Inferior = ic$percent[4],
    IC_Superior = ic$percent[5]
  )
}

tabla_correlaciones <- function( datos, variables, R = 2000 ){
  
  set.seed(10403)
  
  pares <- combn(
    variables,
    2,
    simplify = FALSE
  )
  
  metodos <- c(
    "pearson",
    "spearman",
    "kendall"
  )
  
  resultados <- lapply(
    pares,
    function(par){
      
      lapply(
        metodos,
        function(metodo){
          
          cor_boot_id(
            datos = datos,
            var1 = par[1],
            var2 = par[2],
            metodo = metodo,
            R = R
          )
        }
      ) |>
        dplyr::bind_rows()
    }
  ) |>
    dplyr::bind_rows()
  
  resultados
}

resultados_correlacion <- tabla_correlaciones( tabla_descriptiva, variables_cor, R = 2000 )

matriz_pearson <- crear_matriz(
  resultados_correlacion,
  "pearson",
  names(nombres_grafico)
)

matriz_spearman <- crear_matriz(
  resultados_correlacion,
  "spearman",
  names(nombres_grafico)
)

matriz_kendall <- crear_matriz(
  resultados_correlacion,
  "kendall",
  names(nombres_grafico)
)

colnames(matriz_pearson) <- nombres_grafico; rownames(matriz_pearson) <- nombres_grafico
colnames(matriz_spearman) <- nombres_grafico; rownames(matriz_spearman) <- nombres_grafico
colnames(matriz_kendall) <- nombres_grafico; rownames(matriz_kendall) <- nombres_grafico

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *05.3. Presentación de los resultados correlacionales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resultados_correlacion_final <- resultados_correlacion |>
  dplyr::mutate(
    Variable_1 = dplyr::recode(
      Variable_1,
      !!!nombres_bonitos
    ),
    Variable_2 = dplyr::recode(
      Variable_2,
      !!!nombres_bonitos
    ),
    Metodo = dplyr::recode(
      Metodo,
      pearson = "Pearson",
      spearman = "Spearman",
      kendall = "Kendall"
    ),
    Coeficiente = round(
      Coeficiente,
      3
    ),
    IC95 = paste0(
      "[",
      round(IC_Inferior, 3),
      "; ",
      round(IC_Superior, 3),
      "]"
    )
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Tabla de resultados
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resultados_correlacion_final |>
  dplyr::select(
    Variable_1,
    Variable_2,
    Metodo,
    N_Observaciones,
    N_Estudiantes,
    Coeficiente,
    IC95
  )


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *05.4. Contraste de la hipótesis de trabajo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Comparación de las correlaciones de Pearson entre
# la carga percibida y la carga declarada mediante
# bitácora, y entre la carga percibida y la carga
# estimada mediante SCT.
#
# Se utilizan las mismas observaciones para ambas
# correlaciones y 2000 réplicas bootstrap agrupadas
# por estudiante.

datos_hipotesis <- tabla_descriptiva |>
  dplyr::select(
    ID,
    Asignatura,
    Carga_Percibida_Encuesta,
    Carga_Declarada_Bitacora,
    Carga_academica_efectiva
  ) |>
  tidyr::drop_na()

# Comprobación de la muestra

datos_hipotesis |>
  dplyr::summarise(
    N_Observaciones = dplyr::n(),
    N_Estudiantes = dplyr::n_distinct(ID),
    N_Asignaturas = dplyr::n_distinct(Asignatura)
  )


correlaciones_hipotesis <- function(datos) {
  
  r_bitacora <- cor(
    datos$Carga_Percibida_Encuesta,
    datos$Carga_Declarada_Bitacora,
    method = "pearson"
  )
  
  r_sct <- cor(
    datos$Carga_Percibida_Encuesta,
    datos$Carga_academica_efectiva,
    method = "pearson"
  )
  
  c(
    Percibida_Bitacora = r_bitacora,
    Percibida_SCT = r_sct,
    Diferencia = r_bitacora - r_sct
  )
}

# Correlaciones observadas

resultado_hipotesis <- correlaciones_hipotesis(
  datos_hipotesis
)

resultado_hipotesis


# Semilla para reproducibilidad

set.seed(10403)

B <- 2000

# Separación de las observaciones por estudiante

datos_por_estudiante <- split(
  datos_hipotesis,
  datos_hipotesis$ID
)

n_estudiantes <- length(datos_por_estudiante)

# Bootstrap agrupado por estudiante

bootstrap_hipotesis <- replicate(B, {
  
  indices <- sample(
    seq_len(n_estudiantes),
    size = n_estudiantes,
    replace = TRUE
  )
  
  muestra_boot <- dplyr::bind_rows(
    datos_por_estudiante[indices]
  )
  
  correlaciones_hipotesis(muestra_boot)
  
})

bootstrap_hipotesis <- as.data.frame(
  t(bootstrap_hipotesis)
)

tabla_contraste_hipotesis <- tibble::tibble(
  
  Medida = names(resultado_hipotesis),
  
  Estimacion = as.numeric(
    resultado_hipotesis
  ),
  
  IC_Inferior = vapply(
    bootstrap_hipotesis,
    function(x) {
      quantile(x, 0.025, na.rm = TRUE)
    },
    numeric(1)
  ),
  
  IC_Superior = vapply(
    bootstrap_hipotesis,
    function(x) {
      quantile(x, 0.975, na.rm = TRUE)
    },
    numeric(1)
  )
  
)

print(
  tabla_contraste_hipotesis,
  width = Inf
)

# Comprobación de las réplicas válidas

colSums(is.finite(
  as.matrix(bootstrap_hipotesis)
))

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *05.5. Representación gráfica de las matrices de correlación*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

corrplot::corrplot(
  matriz_pearson,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.srt = 45,
  diag = TRUE,
  title = "Correlación de Pearson",
  mar = c(0, 0, 2, 0)
)

corrplot::corrplot(
  matriz_spearman,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.srt = 45,
  diag = TRUE,
  title = "Correlación de Spearman",
  mar = c(0, 0, 2, 0)
)

corrplot::corrplot(
  matriz_kendall,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.srt = 45,
  diag = TRUE,
  title = "Correlación de Kendall",
  mar = c(0, 0, 2, 0)
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *05.6. Gráfico de correlaciones e intervalos de confianza*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

grafico_correlaciones <- resultados_correlacion |>
  dplyr::mutate(
    
    Variable_1 = dplyr::recode( Variable_1, !!!nombres_grafico ),
    Variable_2 = dplyr::recode( Variable_2, !!!nombres_grafico ),
    Relacion = paste( Variable_1, "–", Variable_2 ),
    
    Metodo = dplyr::recode(
      Metodo,
      pearson = "Pearson",
      spearman = "Spearman",
      kendall = "Kendall"
    )
  )

modelo_correlacion <- ggplot(
  grafico_correlaciones,
  aes( x = Coeficiente, y = Relacion, shape = Metodo )
) +
  geom_vline(
    xintercept = 0,
    linetype = 2
  ) +
  geom_errorbar(
    aes(
      xmin = IC_Inferior,
      xmax = IC_Superior
    ),
    width = 0.15,
    position = position_dodge(width = 0.5)
  ) +
  geom_point(
    size = 3,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Correlaciones entre medidas de carga académica",
    subtitle = "Coeficientes e intervalos de confianza del 95%",
    x = "Coeficiente de correlación",
    y = NULL,
    shape = "Método"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    legend.text = element_text(size = 12),
    plot.title = element_text(size = 14)
  )

ggsave(
  filename = "Modelo_Correlación_Conjunto.png",
  path = ruta_figuras,
  modelo_correlacion,
  width = 10,
  height = 6,
  dpi = 300
)


# 06. Preparación de las bases para el análisis estadístico ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.1. Selección e integración de variables explicativas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_factores <- tabla_factores %>%
  filter(!(
    is.na(Dificultad_Percibida_Encuesta) &
      is.na(Importancia_Percibida_Encuesta) &
      is.na(Motivacion_Percibida_Encuesta) &
      is.na(Dedicacion_Rendimiento_Encuesta)))

tabla_completa <- left_join(
  tabla_descriptiva,
  tabla_factores
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.2. Codificación de variables perceptivas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


c_likert <- c( "Semestre_Abrumador", "Tiempo_Insuficiente", "Estres_percibido", "Dificultad_Percibida_Encuesta", "Importancia_Percibida_Encuesta", "Motivacion_Percibida_Encuesta", "Dedicacion_Rendimiento_Encuesta")
for (n in c_likert) {tabla_completa[[n]] <- as.numeric(likert(tabla_completa[[n]]))}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.3. Codificación de variables binarias*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_completa <- tabla_completa %>%
  mutate(Factor_Salud = ifelse(Factor_Salud =="si", 1, 0))


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.4. Normalización complementaria de carreras*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_completa[["Carrera"]] <- Carreras(tabla_completa[["Carrera"]])


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.5. Construcción de las bases para la modelación*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

c_dummys <- c("Factor_Viaje", "Factor_Responsabilidad", "Factor_Financiamiento", "Factor_Establecimiento_Escolar", "Asignatura", "Carrera")
c_dummys_2 <- c("Factor_Viaje", "Factor_Responsabilidad", "Factor_Financiamiento", "Factor_Establecimiento_Escolar")

tabla_completa_2 <- tabla_completa |>
  select(!c("TEL"))

tabla_completa <- dummy_columns(
  tabla_completa,
  select_columns = c_dummys,
  remove_selected_columns = TRUE,
  remove_first_dummy = TRUE
)


names(tabla_completa) <- gsub(
  "^(Factor_Viaje|Factor_Responsabilidad|Factor_Financiamiento|Factor_Establecimiento_Escolar|Asignatura|Carrera)",
  "\\1_",
  names(tabla_completa)
)

tabla_completa <- tabla_completa %>%
  select(
    ID,
    Carga_academica_efectiva,
    TEL,
    Carga_Declarada_Encuesta,
    Carga_Declarada_Bitacora,
    Carga_Percibida_Encuesta,
    Nota,
    starts_with("Carrera_"),
    starts_with("Asignatura_"),
    all_of(c_likert),
    Factor_Salud,
    everything()
  )

tabla_completa_2 <- tabla_completa_2 %>%
  select(
    ID,
    Carga_academica_efectiva,
    Carga_Declarada_Encuesta,
    Carga_Declarada_Bitacora,
    Carga_Percibida_Encuesta,
    Nota,
    Carrera,
    Asignatura,
    all_of(c_likert),
    Factor_Salud,
    everything()
  )


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.6. Estandarización final de nombres y categorías*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

names(tabla_completa) <- avreviacion(names(tabla_completa))
# remplaza los espacios con "_"
names(tabla_completa) <- gsub("\\s+", "_", names(tabla_completa))

# Abrevia los nombres que son demasiados largos
names(tabla_completa_2) <- avreviacion(names(tabla_completa_2))
lista <- c("Factor_Responsabilidad", "Factor_Viaje", "Factor_Financiamiento", "Factor_Establecimiento_Escolar", "Asignatura", "Carrera")
for (col in lista) {tabla_completa_2[col] <- lapply(tabla_completa_2[col], avreviacion)}
names(tabla_completa_2) <- gsub("\\s+", "_", names(tabla_completa_2))

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.7. Preparación complementaria de las variables de análisis*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Cálculo de las discrepancias, codificación de
# variables categóricas y separación de los tipos
# de responsabilidad declarados por los estudiantes.


tabla_completa_2 <- tabla_completa_2 |>
  mutate(
    Dif_Encuesta = Carga_Declarada_Encuesta - Carga_academica_efectiva,
    Dif_Bitacora = Carga_Declarada_Bitacora - Carga_academica_efectiva
  )

tabla_completa_2$Carrera <- factor(tabla_completa_2$Carrera)
tabla_completa_2$Asignatura <- factor(tabla_completa_2$Asignatura)

tabla_completa_2 <- tabla_completa_2 |>
  mutate(
    Responsabilidad_Cuidado = ifelse(
      Factor_Responsabilidad %in%
        c("si_cuidado", "si_financiaro_cuidado"),
      1, 0
    ),
    
    Responsabilidad_Financiera = ifelse(
      Factor_Responsabilidad %in%
        c("si_financiaro", "si_financiaro_cuidado"),
      1, 0
    )
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.8. Evaluación del posible sesgo por datos faltantes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Construcción de una base a nivel de estudiante
# para evaluar diferencias entre quienes presentan
# al menos un registro válido de bitácora y quienes
# no disponen de esta información.
#
# Las variables asociadas a asignaturas se resumen
# por estudiante para evitar la pseudorreplicación.


sesgo_estudiantes <- tabla_completa_2 |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    
    RespondioBitacora = any(
      !is.na(Carga_Declarada_Bitacora)
    ),
    
    Nota_Promedio = mean(Nota, na.rm = TRUE),
    
    Carga_Percibida_Promedio =
      mean(Carga_Percibida_Encuesta, na.rm = TRUE),
    
    Dificultad_Promedio =
      mean(Dificultad_Percibida_Encuesta, na.rm = TRUE),
    
    Importancia_Promedio =
      mean(Importancia_Percibida_Encuesta, na.rm = TRUE),
    
    Motivacion_Promedio =
      mean(Motivacion_Percibida_Encuesta, na.rm = TRUE),
    
    Dedicacion_Rendimiento_Promedio =
      mean(Dedicacion_Rendimiento_Encuesta, na.rm = TRUE),
    
    Carrera = dplyr::first(Carrera),
    Nivel = dplyr::first(Nivel),
    
    Semestre_Abrumador = dplyr::first(Semestre_Abrumador),
    Tiempo_Insuficiente = dplyr::first(Tiempo_Insuficiente),
    Estres_percibido = dplyr::first(Estres_percibido),
    
    Factor_Salud = dplyr::first(Factor_Salud),
    Responsabilidad_Financiera = dplyr::first(Responsabilidad_Financiera),
    Responsabilidad_Cuidado = dplyr::first(Responsabilidad_Cuidado),
    Factor_Viaje = dplyr::first(Factor_Viaje),
    Factor_Financiamiento = dplyr::first(Factor_Financiamiento),
    Factor_Establecimiento_Escolar =
      dplyr::first(Factor_Establecimiento_Escolar),
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    dplyr::across(
      c(
        Nota_Promedio,
        Carga_Percibida_Promedio,
        Dificultad_Promedio,
        Importancia_Promedio,
        Motivacion_Promedio,
        Dedicacion_Rendimiento_Promedio
      ),
      ~ dplyr::if_else(is.nan(.x), NA_real_, .x)
    )
  )

nrow(sesgo_estudiantes)

table(sesgo_estudiantes$RespondioBitacora)

sesgo_estudiantes |>
  summarise(
    NA_Nota = sum(is.na(Nota_Promedio)),
    NA_Carga = sum(is.na(Carga_Percibida_Promedio)),
    NA_Dificultad = sum(is.na(Dificultad_Promedio)),
    NA_Importancia = sum(is.na(Importancia_Promedio)),
    NA_Motivacion = sum(is.na(Motivacion_Promedio)),
    NA_Dedicacion = sum(is.na(Dedicacion_Rendimiento_Promedio))
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.9. Selección de variables para la evaluación del sesgo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Variables categóricas
variables_categoricas <- c(
  "Carrera",
  "Nivel",
  "Factor_Salud",
  "Responsabilidad_Financiera",
  "Responsabilidad_Cuidado",
  "Factor_Viaje",
  "Factor_Financiamiento",
  "Factor_Establecimiento_Escolar"
)

# Variables cuantitativas y ordinales
variables_ordinales <- c(
  "Nota_Promedio",
  "Carga_Percibida_Promedio",
  "Dificultad_Promedio",
  "Importancia_Promedio",
  "Motivacion_Promedio",
  "Dedicacion_Rendimiento_Promedio",
  "Semestre_Abrumador",
  "Tiempo_Insuficiente",
  "Estres_percibido"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.10. Comparación de variables categóricas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Prueba exacta de Fisher con simulación Monte Carlo
# mediante 100000 réplicas.


resultados_fisher <- lapply(
  variables_categoricas,
  function(variable) {
    
    set.seed(10403)
    
    datos <- sesgo_estudiantes |>
      dplyr::select(
        RespondioBitacora,
        dplyr::all_of(variable)
      ) |>
      tidyr::drop_na()
    
    tabla <- table(
      datos[[variable]],
      datos$RespondioBitacora
    )
    
    prueba <- fisher.test(
      tabla,
      simulate.p.value = TRUE,
      B = 100000
    )
    
    data.frame(
      Variable = variable,
      N = nrow(datos),
      P_value = prueba$p.value
    )
  }
) |>
  dplyr::bind_rows()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.11. Comparación de variables cuantitativas y ordinales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Comparación entre estudiantes con y sin registros
# de bitácora mediante la prueba de Wilcoxon
# para muestras independientes.

resultados_wilcox <- lapply(
  variables_ordinales,
  function(variable) {
    
    set.seed(10403)
    
    datos <- sesgo_estudiantes |>
      dplyr::select(
        RespondioBitacora,
        dplyr::all_of(variable)
      ) |>
      tidyr::drop_na()
    
    prueba <- wilcox.test(
      datos[[variable]] ~
        datos$RespondioBitacora,
      exact = FALSE
    )
    
    data.frame(
      Variable = variable,
      N = nrow(datos),
      P_value = prueba$p.value
    )
  }
) |>
  dplyr::bind_rows()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.12. Consolidación de resultados y ajuste por comparaciones múltiples*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Integración de los resultados de Fisher y Wilcoxon,
# aplicando el ajuste de Benjamini-Hochberg.

resultados_sesgo <- bind_rows(
  resultados_fisher |>
    mutate(Prueba = "Fisher"),
  
  resultados_wilcox |>
    mutate(Prueba = "Wilcoxon")
) |>
  mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  ) |>
  select(
    Variable,
    Prueba,
    N,
    P_value,
    P_ajustado
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *06.13. Presentación y almacenamiento de los resultados del sesgo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resultados_sesgo
nombres_sesgo <- names(sesgo_estudiantes)



save(
  nombres_sesgo,
  resultados_sesgo,
  file = file.path(
    ruta_objetos,
    "Sesgo_Encontrado.RData"
  )
)


# 07. Análisis de discrepancias respecto de la carga académica estimada mediante SCT ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.1. Cálculo de las discrepancias*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Las discrepancias se calculan restando la carga
# estimada mediante SCT a la carga declarada.
#
# Diferencia positiva: carga declarada superior al SCT.
# Diferencia negativa: carga declarada inferior al SCT.

tabla_descriptiva <- tabla_descriptiva |>
  mutate(
    Dif_Encuesta = Carga_Declarada_Encuesta - Carga_academica_efectiva,
    Dif_Bitacora = Carga_Declarada_Bitacora - Carga_academica_efectiva
  )

datos_encuesta <- tabla_descriptiva |>
  dplyr::select(
    ID,
    Asignatura,
    Carga_academica_efectiva,
    Carga_Declarada_Encuesta
  ) |>
  tidyr::drop_na( Carga_academica_efectiva, Carga_Declarada_Encuesta ) |>
  dplyr::mutate(
    Diferencia = Carga_Declarada_Encuesta - Carga_academica_efectiva,
    Promedio = (Carga_Declarada_Encuesta + Carga_academica_efectiva) / 2,
    Error_Porcentual = 100 * Diferencia / Carga_academica_efectiva
  )


datos_bitacora <- tabla_descriptiva |>
  dplyr::select(
    ID,
    Asignatura,
    Carga_academica_efectiva,
    Carga_Declarada_Bitacora
  ) |>
  tidyr::drop_na( Carga_academica_efectiva, Carga_Declarada_Bitacora ) |>
  dplyr::mutate(
    Diferencia = Carga_Declarada_Bitacora - Carga_academica_efectiva,
    Promedio = (Carga_Declarada_Bitacora + Carga_academica_efectiva) / 2,
    Error_Porcentual = 100 * Diferencia / Carga_academica_efectiva
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.2. Estadísticos descriptivos de las discrepancias*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Resumen de las discrepancias Encuesta--SCT y
# Bitácora--SCT mediante medidas de tendencia central,
# dispersión y proporciones de diferencias positivas
# y negativas.


tabla_comparativa <- dplyr::bind_rows(
  
  datos_encuesta |>
    dplyr::summarise(
      Comparacion = "SCT -- Encuesta",
      N = dplyr::n(),
      SCT_Media = mean(Carga_academica_efectiva),
      Encuesta_Bitacora_Media = mean(Carga_Declarada_Encuesta),
      Diferencia_Media = mean(Diferencia),
      Diferencia_SD = sd(Diferencia),
      Diferencia_Mediana = median(Diferencia),
      Diferencia_Q1 = quantile(Diferencia, 0.25),
      Diferencia_Q3 = quantile(Diferencia, 0.75),
      Prop_Negativa = mean(Diferencia < 0),
      Prop_Positiva = mean(Diferencia > 0)
    ),
  
  datos_bitacora |>
    dplyr::summarise(
      Comparacion = "SCT -- Bitácora",
      N = dplyr::n(),
      SCT_Media = mean(Carga_academica_efectiva),
      Encuesta_Bitacora_Media = mean(Carga_Declarada_Bitacora),
      Diferencia_Media = mean(Diferencia),
      Diferencia_SD = sd(Diferencia),
      Diferencia_Mediana = median(Diferencia),
      Diferencia_Q1 = quantile(Diferencia, 0.25),
      Diferencia_Q3 = quantile(Diferencia, 0.75),
      Prop_Negativa = mean(Diferencia < 0),
      Prop_Positiva = mean(Diferencia > 0)
    )
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.3. Distribución de las discrepancias*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


histograma_Dif_Encuesta <- ggplot(
  datos_encuesta,
  aes(Diferencia)
) +
  geom_histogram(bins = 30) +
  geom_vline(
    xintercept = 0,
    colour = "red",
    linetype = 2,
    linewidth = 1
  ) +
  labs(
    x = "Discrepancia (Encuesta - SCT)",
    y = "Frecuencia"
  ) +
  theme_minimal()

histograma_Dif_Bitacora <- ggplot(
  datos_bitacora,
  aes(Diferencia)
) +
  geom_histogram(bins = 30) +
  geom_vline(
    xintercept = 0,
    colour = "red",
    linetype = 2,
    linewidth = 1
  ) +
  labs(
    x = "Discrepancia (Bitácora - SCT)",
    y = "Frecuencia"
  ) +
  theme_minimal()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.4. Análisis de Bland-Altman y límites de acuerdo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estimación de las diferencias medias y los límites
# de acuerdo entre las medidas de carga académica.
#
# Se considera la estructura de observaciones repetidas
# por estudiante mediante modelos de efectos mixtos.


resultado_ba_encuesta <- bland_altman_repetido(datos_encuesta)

resultado_ba_encuesta_final <- datos_encuesta |>
  dplyr::summarise(
    N = dplyr::n(),
    Sesgo = mean(Diferencia),
    SD_Diferencia = sd(Diferencia),
    Limite_Inferior = Sesgo - 1.96 * SD_Diferencia,
    Limite_Superior = Sesgo + 1.96 * SD_Diferencia
  )

resultado_ba_bitacora <- bland_altman_repetido(datos_bitacora)

# Presentación de los resultados de Bland-Altman


resultado_ba_encuesta_final
resultado_ba_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.5. Evaluación de la tendencia de las discrepancias*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de la asociación entre las diferencias
# y el promedio de las medidas mediante modelos
# mixtos con intercepto aleatorio por estudiante.
#
# Esta asociación no constituye por sí sola evidencia
# de sesgo proporcional, debido al acoplamiento
# matemático entre las diferencias y los promedios.


# Centrar el promedio de las mediciones
datos_encuesta <- datos_encuesta |>
  mutate(
    Promedio_C = Promedio - mean(Promedio)
  )

datos_bitacora <- datos_bitacora |>
  mutate(
    Promedio_C = Promedio - mean(Promedio)
  )

# Modelo mixto: Encuesta - SCT

modelo_ba_tendencia_encuesta <- lmer(
  Diferencia ~ Promedio_C + (1 | ID),
  data = datos_encuesta,
  REML = TRUE
)

# Modelo mixto: Bitácora - SCT

modelo_ba_tendencia_bitacora <- lmer(
  Diferencia ~ Promedio_C + (1 | ID),
  data = datos_bitacora,
  REML = TRUE
)

# Encuesta - SCT

summary(modelo_ba_tendencia_encuesta)
VarCorr(modelo_ba_tendencia_encuesta)
isSingular(modelo_ba_tendencia_encuesta)

# Bitácora - SCT

summary(modelo_ba_tendencia_bitacora)
VarCorr(modelo_ba_tendencia_bitacora)
isSingular(modelo_ba_tendencia_bitacora)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.6. Construcción de límites de acuerdo condicionales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Cálculo de la diferencia media y los límites de
# acuerdo en función del promedio de las mediciones.

crear_limites_ba <- function(modelo, datos, n = 100) {
  
  vc <- as.data.frame(VarCorr(modelo))
  
  var_id <- vc$vcov[vc$grp == "ID"]
  var_residual <- vc$vcov[vc$grp == "Residual"]
  
  sd_total <- sqrt(var_id + var_residual)
  
  beta <- fixef(modelo)
  
  promedio_original <- mean(datos$Promedio)
  
  predicciones <- data.frame(
    Promedio = seq(
      min(datos$Promedio),
      max(datos$Promedio),
      length.out = n
    )
  )
  
  predicciones$Promedio_C <-
    predicciones$Promedio - promedio_original
  
  predicciones$Sesgo <-
    beta["(Intercept)"] +
    beta["Promedio_C"] * predicciones$Promedio_C
  
  predicciones$Limite_Inferior <-
    predicciones$Sesgo - 1.96 * sd_total
  
  predicciones$Limite_Superior <-
    predicciones$Sesgo + 1.96 * sd_total
  
  predicciones
}

#limites

limites_encuesta <- crear_limites_ba(
  modelo_ba_tendencia_encuesta,
  datos_encuesta
)

limites_bitacora <- crear_limites_ba(
  modelo_ba_tendencia_bitacora,
  datos_bitacora
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.7. Gráficos de Bland-Altman con límites condicionales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Bland-Altman: Encuesta - SCT

Bland_Altman_Condicional_Encuesta  <- ggplot(
  datos_encuesta,
  aes(x = Promedio, y = Diferencia)
) +
  geom_ribbon(
    data = limites_encuesta,
    aes(
      x = Promedio,
      ymin = Limite_Inferior,
      ymax = Limite_Superior
    ),
    inherit.aes = FALSE,
    alpha = 0.15
  ) +
  geom_point(alpha = 0.5) +
  geom_line(
    data = limites_encuesta,
    aes(x = Promedio, y = Sesgo),
    color = "blue",
    linewidth = 1
  ) +
  geom_line(
    data = limites_encuesta,
    aes(x = Promedio, y = Limite_Inferior),
    color = "red",
    linetype = "dashed"
  ) +
  geom_line(
    data = limites_encuesta,
    aes(x = Promedio, y = Limite_Superior),
    color = "red",
    linetype = "dashed"
  ) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  labs(
    title = "Bland-Altman: Encuesta - SCT",
    x = "Promedio de las mediciones",
    y = "Diferencia entre las mediciones"
  ) +
  theme_minimal()

# Bland-Altman: Bitácora - SCT

Bland_Altman_Condicional_Bitacora  <- ggplot(
  datos_bitacora,
  aes(x = Promedio, y = Diferencia)
) +
  geom_ribbon(
    data = limites_bitacora,
    aes(
      x = Promedio,
      ymin = Limite_Inferior,
      ymax = Limite_Superior
    ),
    inherit.aes = FALSE,
    alpha = 0.15
  ) +
  geom_point(alpha = 0.5) +
  geom_line(
    data = limites_bitacora,
    aes(x = Promedio, y = Sesgo),
    color = "blue",
    linewidth = 1
  ) +
  geom_line(
    data = limites_bitacora,
    aes(x = Promedio, y = Limite_Inferior),
    color = "red",
    linetype = "dashed"
  ) +
  geom_line(
    data = limites_bitacora,
    aes(x = Promedio, y = Limite_Superior),
    color = "red",
    linetype = "dashed"
  ) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  labs(
    title = "Bland-Altman: Bitácora - SCT",
    x = "Promedio de las mediciones",
    y = "Diferencia entre las mediciones"
  ) +
  theme_minimal()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.8. Tabla de resultados de Bland-Altman*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_bland_altman <- data.frame(
  
  Comparacion = c(
    "Encuesta - SCT",
    "Bitácora - SCT"
  ),
  
  N = c(
    nrow(datos_encuesta),
    nrow(datos_bitacora)
  ),
  
  Sesgo = c(
    resultado_ba_encuesta$Sesgo,
    resultado_ba_bitacora$Sesgo
  ),
  
  Limite_Inferior = c(
    resultado_ba_encuesta$Limite_Inferior,
    resultado_ba_bitacora$Limite_Inferior
  ),
  
  Limite_Superior = c(
    resultado_ba_encuesta$Limite_Superior,
    resultado_ba_bitacora$Limite_Superior
  )
)

tabla_bland_altman

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.9. Diagnóstico de los modelos de Bland-Altman*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de los componentes de varianza y
# comprobación de ajustes singulares.


modelo_ba_encuesta <- lmer(
  Diferencia ~ 1 + (1 | ID),
  data = datos_encuesta,
  REML = TRUE
)

modelo_ba_bitacora <- lmer(
  Diferencia ~ 1 + (1 | ID),
  data = datos_bitacora,
  REML = TRUE
)

VarCorr(modelo_ba_encuesta)
VarCorr(modelo_ba_bitacora)

lme4::isSingular(
  modelo_ba_encuesta,
  tol = 1e-4
)

lme4::isSingular(
  modelo_ba_bitacora,
  tol = 1e-4
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.10. Gráficos de Bland-Altman con límites constantes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


Bland_Altman_Dif_Encuesta <- ggplot(
  datos_encuesta,
  aes(Promedio, Diferencia)
) +
  geom_point(alpha = 0.5) +
  geom_hline( yintercept = resultado_ba_encuesta$Sesgo, colour = "blue", linewidth = 1 ) +
  geom_hline( yintercept = resultado_ba_encuesta$Limite_Superior, colour = "red", linetype = 2 ) +
  geom_hline( yintercept = resultado_ba_encuesta$Limite_Inferior, colour = "red", linetype = 2 ) +
  
  labs(
    x = "Promedio de ambas medidas (horas/semana)",
    y = "Encuesta - SCT (horas/semana)",
    title = "Bland--Altman: Encuesta y SCT"
  ) +
  
  theme_minimal()

Bland_Altman_Dif_Bitacora <- ggplot(
  datos_bitacora,
  aes(Promedio, Diferencia)
) +
  geom_point(alpha = 0.5) +
  
  geom_hline( yintercept = resultado_ba_bitacora$Sesgo, colour = "blue", linewidth = 1 ) +
  geom_hline( yintercept = resultado_ba_bitacora$Limite_Superior, colour = "red", linetype = 2 ) +
  geom_hline( yintercept = resultado_ba_bitacora$Limite_Inferior, colour = "red", linetype = 2 ) +
  
  labs(
    x = "Promedio de ambas medidas (horas/semana)",
    y = "Bitácora - SCT (horas/semana)",
    title = "Bland--Altman: Bitácora y SCT"
  ) +
  
  theme_minimal()



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *07.11. Almacenamiento de los resultados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

save(
  # Estadísticos descriptivos
  tabla_comparativa,
  
  # Histogramas
  histograma_Dif_Encuesta,
  histograma_Dif_Bitacora,
  
  # Tabla de Bland-Altman
  tabla_bland_altman,
  
  # Gráficos con límites constantes
  Bland_Altman_Dif_Encuesta,
  Bland_Altman_Dif_Bitacora,
  
  # Gráficos con límites condicionales
  Bland_Altman_Condicional_Encuesta,
  Bland_Altman_Condicional_Bitacora,
  
  file = file.path(
    ruta_objetos,
    "Datos_Bland_altman.RData"
  )
)


# 08. Análisis de sensibilidad ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.1. Sensibilidad al número de semanas considerado*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de las discrepancias bajo los escenarios
# definidos en semanas_sensibilidad.
#
# La carga estimada mediante SCT y la carga declarada
# mediante encuesta se recalculan para cada escenario.
# La carga declarada mediante bitácora se mantiene
# constante, debido a su procedimiento independiente
# de conversión a horas semanales.

generar_escenarios_sensibilidad <- function(
    datos,
    columna_bitacora = "Carga_Declarada_Bitacora",
    incluir_encuesta = TRUE
) {
  
  for (s in semanas_sensibilidad) {
    
    factor_conversion <- semanas_principal / s
    
    # Carga estimada mediante SCT
    datos[[paste0("SCT_", s)]] <-
      datos$Carga_academica_efectiva *
      factor_conversion
    
    # Carga declarada mediante encuesta
    if (incluir_encuesta) {
      
      datos[[paste0("Encuesta_", s)]] <-
        datos$Carga_Declarada_Encuesta *
        factor_conversion
      
      datos[[paste0("Dif_Encuesta_", s)]] <-
        datos[[paste0("Encuesta_", s)]] -
        datos[[paste0("SCT_", s)]]
    }
    
    # Carga declarada mediante bitácora
    datos[[paste0("Bitacora_", s)]] <-
      datos[[columna_bitacora]]
    
    datos[[paste0("Dif_Bitacora_", s)]] <-
      datos[[paste0("Bitacora_", s)]] -
      datos[[paste0("SCT_", s)]]
  }
  
  datos
}

# Generación de los escenarios de sensibilidad

tabla_sensibilidad <- generar_escenarios_sensibilidad(
  tabla_descriptiva
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.2. Estadísticos descriptivos por escenario temporal*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resumir_escenario_temporal <- function(
    datos,
    fuente,
    semanas
) {
  
  columna_sct <- paste0("SCT_", semanas)
  columna_declarada <- paste0(fuente, "_", semanas)
  columna_diferencia <- paste0("Dif_", fuente, "_", semanas)
  
  comparacion <- if (fuente == "Encuesta") {
    "Encuesta - SCT"
  } else {
    "Bitácora - SCT"
  }
  
  datos |>
    tidyr::drop_na(
      dplyr::all_of(
        c(columna_sct, columna_declarada)
      )
    ) |>
    dplyr::summarise(
      Comparacion = comparacion,
      Semanas = semanas,
      N = dplyr::n(),
      
      Media_SCT = mean(.data[[columna_sct]]),
      
      Media_Declarada = mean(
        .data[[columna_declarada]]
      ),
      
      Media_Diferencia = mean(
        .data[[columna_diferencia]]
      ),
      
      SD_Diferencia = sd(
        .data[[columna_diferencia]]
      ),
      
      Mediana_Diferencia = median(
        .data[[columna_diferencia]]
      ),
      
      Q1_Diferencia = quantile(
        .data[[columna_diferencia]], 0.25
      ),
      
      Q3_Diferencia = quantile(
        .data[[columna_diferencia]], 0.75
      ),
      
      Prop_Negativa = mean(
        .data[[columna_diferencia]] < 0
      ),
      
      Prop_Positiva = mean(
        .data[[columna_diferencia]] > 0
      )
    )
}

# Generación de los estadísticos descriptivos

resumen_sensibilidad <- dplyr::bind_rows(
  
  lapply(c("Encuesta", "Bitacora"), function(fuente) {
    
    dplyr::bind_rows(
      
      lapply(semanas_sensibilidad, function(s) {
        
        resumir_escenario_temporal(
          tabla_sensibilidad,
          fuente,
          s
        )
        
      })
      
    )
    
  })
  
)

print(resumen_sensibilidad, width = Inf, n = Inf)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.3. Intervalos de confianza de las discrepancias Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Ajuste de modelos mixtos independientes para cada
# escenario temporal.
#
# Se comparan estructuras con intercepto aleatorio
# por estudiante y estructuras con interceptos
# aleatorios por estudiante y asignatura.

datos_ic_bitacora <- tabla_sensibilidad |>
  dplyr::select(
    ID,
    Asignatura,
    dplyr::starts_with("Dif_Bitacora_")
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("Dif_Bitacora_"),
    names_to = "Escenario",
    values_to = "Discrepancia"
  ) |>
  dplyr::mutate(
    Semanas = factor(
      gsub("Dif_Bitacora_", "", Escenario),
      levels = as.character(semanas_sensibilidad)
    ),
    ID = factor(ID),
    Asignatura = factor(Asignatura)
  ) |>
  tidyr::drop_na(Discrepancia)

datos_por_escenario <- split(
  datos_ic_bitacora,
  datos_ic_bitacora$Semanas
)

# Comprobación

sapply(datos_por_escenario, nrow)

#Modelo Mixto
modelos_ic_bitacora_ID <- lapply(
  datos_por_escenario,
  function(datos) {
    
    lme4::lmer(
      Discrepancia ~ 1 + (1 | ID),
      data = datos,
      REML = TRUE
    )
    
  }
)

modelos_ic_bitacora_ID_Asignatura <- lapply(
  datos_por_escenario,
  function(datos) {
    
    lme4::lmer(
      Discrepancia ~ 1 + (1 | ID) + (1 | Asignatura),
      data = datos,
      REML = TRUE
    )
    
  }
)

# Evaluación de singularidad

diagnostico_ic_bitacora <- tibble::tibble(
  
  Semanas = names(datos_por_escenario),
  
  Singular_ID = sapply(
    modelos_ic_bitacora_ID,
    lme4::isSingular
  ),
  
  Singular_ID_Asignatura = sapply(
    modelos_ic_bitacora_ID_Asignatura,
    lme4::isSingular
  ),
  
  AIC_ID = sapply(
    modelos_ic_bitacora_ID,
    AIC
  ),
  
  AIC_ID_Asignatura = sapply(
    modelos_ic_bitacora_ID_Asignatura,
    AIC
  )
  
)

print(diagnostico_ic_bitacora, width = Inf)

# Componentes de varianza: modelo por estudiante

lapply(
  modelos_ic_bitacora_ID,
  function(modelo) {
    as.data.frame(lme4::VarCorr(modelo))
  }
)

# Componentes de varianza: modelo por estudiante
# y asignatura

lapply(
  modelos_ic_bitacora_ID_Asignatura,
  function(modelo) {
    as.data.frame(lme4::VarCorr(modelo))
  }
)

obtener_ic_sensibilidad <- function(modelos, datos) {
  
  purrr::map_dfr(names(modelos), function(s) {
    
    modelo <- modelos[[s]]
    
    datos_escenario <- datos[[s]]
    
    estimacion <- emmeans::emmeans(
      modelo,
      specs = ~ 1,
      lmer.df = "kenward-roger"
    )
    
    intervalo <- as.data.frame(
      confint(estimacion, level = 0.95)
    )
    
    tibble::tibble(
      Semanas = as.numeric(s),
      N = nrow(datos_escenario),
      N_Estudiantes = dplyr::n_distinct(
        datos_escenario$ID
      ),
      Media_Descriptiva = mean(
        datos_escenario$Discrepancia
      ),
      Media_Estimada = intervalo$emmean,
      SE = intervalo$SE,
      gl = intervalo$df,
      IC_Inferior = intervalo$lower.CL,
      IC_Superior = intervalo$upper.CL,
      Singular = lme4::isSingular(modelo)
    )
    
  })
  
}

# Resultados con intercepto por estudiante

resultados_ic_bitacora_ID <- obtener_ic_sensibilidad(
  modelos_ic_bitacora_ID,
  datos_por_escenario
)

# Resultados con interceptos por estudiante y asignatura

resultados_ic_bitacora_ID_Asignatura <- obtener_ic_sensibilidad(
  modelos_ic_bitacora_ID_Asignatura,
  datos_por_escenario
)

print(resultados_ic_bitacora_ID, width = Inf)

print(resultados_ic_bitacora_ID_Asignatura, width = Inf)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.4. Proporciones de discrepancias e intervalos bootstrap*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estimación de las proporciones de discrepancias
# positivas y negativas para cada escenario temporal.
#
# Los intervalos de confianza se obtienen mediante
# 5000 réplicas bootstrap agrupadas por estudiante.


porporciones_bitacora <- datos_ic_bitacora |>
  dplyr::group_by(Semanas) |>
  dplyr::summarise(
    N = dplyr::n(),
    Observaciones_inferiores = sum(Discrepancia < 0),
    Proporcion = mean(Discrepancia < 0 ),
    Porcentaje = Proporcion * 100,
    .groups = "drop"
  )

porporciones_bitacora

# Número de iteraciones
B <- 5000

#Estudiantes disponibles
ids <- unique(as.character(datos_ic_bitacora$ID))

#separar los registros por estudiante
datos_por_id <- split(
  datos_ic_bitacora,
  as.character(datos_ic_bitacora$ID)
)

# Boostrap por estudiante
set.seed(10403)

bootstrap_resultados <- lapply(seq_len(B), function(b){
  
  # Seleccionar estudiantes con reemplazo
  ids_boot <- sample(
    ids,
    size = length(ids),
    replace = TRUE
  )
  
  # Incorporar todas las observaciones de cada estudiante seleccionado
  muestra_boot <- dplyr::bind_rows(
    lapply(seq_along(ids_boot), function(j){
      dplyr::mutate(
        datos_por_id[[ids_boot[j]]],
        ID_boot = j
      )
    })
  )
  
  muestra_boot |>
    dplyr::group_by(Semanas) |>
    dplyr::summarise(
      Proporcion = mean(Discrepancia < 0),
      .groups = "drop"
    ) |>
    dplyr::mutate(Iteracion = b)
  
  
}) |>
  dplyr::bind_rows()


intervalos_bitacora <- bootstrap_resultados |>
  dplyr::group_by(Semanas) |>
  dplyr::summarise(
    IC_inferior = quantile(Proporcion, 0.025),
    IC_superior = quantile(Proporcion, 0.975),
    .groups = "drop"
  )

# Integrar proporciones originales e intervalos
tabla_proporciones_bitacora <- porporciones_bitacora |>
  dplyr::left_join(
    intervalos_bitacora,
    by = "Semanas"
  ) |>
  dplyr::mutate(
    Porcentaje = round(Porcentaje, 2),
    IC_inferior = round(IC_inferior * 100, 2),
    IC_superior = round(IC_superior * 100, 2)
  )

tabla_proporciones_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.5. Sensibilidad según la cobertura temporal de la bitácora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Restricción del análisis a las combinaciones
# Estudiante--Asignatura que presentan registros
# de bitácora durante al menos tres semanas.

tabla_bitacora_3semanas <- tabla_bitacora |>
  dplyr::filter(Semanas_Registradas >= 3)

# Integración de las horas SCT

tabla_sensibilidad_3semanas <- tabla_bitacora_3semanas |>
  dplyr::inner_join(
    tabla_sensibilidad |>
      dplyr::select(
        ID,
        Asignatura,
        Carga_academica_efectiva
      ),
    by = c("ID", "Asignatura")
  )

# Generación de los escenarios temporales

tabla_sensibilidad_3semanas <-
  generar_escenarios_sensibilidad(
    tabla_sensibilidad_3semanas,
    incluir_encuesta = FALSE
  )

# Observaciones y estudiantes incluidos

tabla_sensibilidad_3semanas |>
  dplyr::summarise(
    N_observaciones = dplyr::n(),
    N_estudiantes = dplyr::n_distinct(ID),
    Semanas_promedio = mean(Semanas_Registradas),
    .groups = "drop"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.6. Sensibilidad al denominador de la bitácora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Cálculo alternativo de la carga semanal declarada
# mediante bitácora, utilizando como denominador
# el número de semanas con actividad registrada
# por el estudiante.
#
# Este procedimiento permite evaluar la sensibilidad
# al denominador definido por asignatura en el
# análisis principal.

semanas_estudiante <- dplyr::bind_rows(
  lapply(2:length(bitacora), function(i) {
    
    fechas <- as.Date(
      as.character(bitacora[[i]]$fecha),
      format = "%Y%m%d"
    )
    
    data.frame(
      ID = names(bitacora)[i],
      Semana = lubridate::floor_date(fechas, unit = "week"),
      Categoria = bitacora[[i]]$categorización
    )
    
  })
) |>
  dplyr::filter(
    !is.na(Semana),
    !is.na(Categoria),
    trimws(tolower(Categoria)) != "sin registro",
    trimws(Categoria) != ""
  ) |>
  dplyr::distinct(ID, Semana) |>
  dplyr::count(ID, name = "Semanas_Actividad")

semanas_estudiante

#Denominadior 
tabla_bitacora_denominador <- tabla_bitacora |>
  dplyr::left_join(
    semanas_estudiante,
    by = "ID"
  ) |>
  dplyr::mutate(
    Carga_Bitacora_Alternativa =
      Horas_Totales / Semanas_Actividad
  )

tabla_bitacora_denominador

# Integración de las horas SCT

tabla_sensibilidad_denominador <- tabla_bitacora_denominador |>
  dplyr::inner_join(
    tabla_sensibilidad |>
      dplyr::select(
        ID,
        Asignatura,
        Carga_academica_efectiva
      ),
    by = c("ID", "Asignatura")
  )

# Generación de los escenarios temporales
# utilizando el denominador alternativo

tabla_sensibilidad_denominador <-
  generar_escenarios_sensibilidad(
    tabla_sensibilidad_denominador,
    columna_bitacora = "Carga_Bitacora_Alternativa",
    incluir_encuesta = FALSE
  )

tabla_sensibilidad_denominador

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.7. Comparación descriptiva de los análisis complementarios*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resumen_sensibilidad_bitacora <- function(datos, variable) {
  
  datos |>
    dplyr::select(
      ID,
      dplyr::all_of(variable)
    ) |>
    tidyr::pivot_longer(
      cols = -ID,
      names_to = "Escenario",
      values_to = "Discrepancia"
    ) |>
    dplyr::group_by(Escenario) |>
    dplyr::summarise(
      N = dplyr::n(),
      Estudiantes = dplyr::n_distinct(ID),
      Media = mean(Discrepancia, na.rm = TRUE),
      SD = sd(Discrepancia, na.rm = TRUE),
      Proporcion_inferior = mean(Discrepancia < 0, na.rm = TRUE),
      .groups = "drop"
    )
}

resumen_sensibilidad_bitacora

# Columnas correspondientes a los escenarios temporales

columnas_dif_bitacora <- paste0(
  "Dif_Bitacora_",
  semanas_sensibilidad
)

# Análisis con tres o más semanas

resumen_3semanas <- resumen_sensibilidad_bitacora(
  tabla_sensibilidad_3semanas,
  columnas_dif_bitacora
)

resumen_3semanas

# Análisis con denominador por estudiante

resumen_denominador <- resumen_sensibilidad_bitacora(
  tabla_sensibilidad_denominador,
  columnas_dif_bitacora
)

resumen_denominador

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.8. Verificación de las semanas registradas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

semanas_por_asignatura <- bitacora_procesada |>
  dplyr::bind_rows(.id = "ID") |>
  dplyr::mutate(
    fecha = as.Date(
      as.character(fecha),
      format = "%Y%m%d"
    ),
    Semana = lubridate::floor_date(fecha, unit = "week")
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("subcategoría"),
    names_to = "Columna",
    values_to = "Asignatura"
  ) |>
  dplyr::filter(
    !is.na(Asignatura),
    Asignatura != ""
  ) |>
  dplyr::distinct(ID, Asignatura, Semana) |>
  dplyr::group_by(ID, Asignatura) |>
  dplyr::summarise(
    Semanas_Registradas = dplyr::n(),
    Primera_Semana = min(Semana),
    Ultima_Semana = max(Semana),
    Semanas = paste(
      sort(unique(Semana)),
      collapse = ", "
    ),
    .groups = "drop"
  )


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.9. Preparación de los análisis complementarios de sensibilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

preparar_datos_sensibilidad <- function(tabla) {
  
  tabla |>
    dplyr::select(
      ID,
      Asignatura,
      dplyr::all_of(
        paste0("Dif_Bitacora_", semanas_sensibilidad)
      )
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::starts_with("Dif_Bitacora_"),
      names_to = "Semanas",
      names_prefix = "Dif_Bitacora_",
      values_to = "Discrepancia"
    ) |>
    dplyr::mutate(
      Semanas = factor(
        Semanas,
        levels = as.character(semanas_sensibilidad)
      ),
      ID = factor(ID),
      Asignatura = factor(Asignatura)
    ) |>
    tidyr::drop_na(
      ID,
      Asignatura,
      Semanas,
      Discrepancia
    )
  
}

# Datos con al menos 3 semanas registradas

datos_3semanas_modelo <- preparar_datos_sensibilidad(
  tabla_sensibilidad_3semanas
)

# Datos con denominador alternativo

datos_denominador_modelo <- preparar_datos_sensibilidad(
  tabla_sensibilidad_denominador
)

# Separación por número de semanas

datos_por_escenario_3semanas <- split(
  datos_3semanas_modelo,
  datos_3semanas_modelo$Semanas
)

datos_por_escenario_denominador <- split(
  datos_denominador_modelo,
  datos_denominador_modelo$Semanas
)

# Comprobación del número de observaciones

sapply(datos_por_escenario_3semanas, nrow)

sapply(datos_por_escenario_denominador, nrow)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.10. Ajuste de modelos mixtos por escenario temporal*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Comparación de estructuras de efectos aleatorios
# para los análisis complementarios de cobertura
# temporal y denominador alternativo.


ajustar_modelos_sensibilidad <- function(
    datos,
    incluir_asignatura = FALSE
) {
  
  formula_modelo <- if (incluir_asignatura) {
    
    Discrepancia ~ 1 + (1 | ID) + (1 | Asignatura)
    
  } else {
    
    Discrepancia ~ 1 + (1 | ID)
    
  }
  
  lapply(datos, function(datos_escenario) {
    
    lme4::lmer(
      formula_modelo,
      data = datos_escenario,
      REML = TRUE
    )
    
  })
  
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Sensibilidad: al menos 3 semanas
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Intercepto aleatorio por estudiante

modelos_3semanas_ID <- ajustar_modelos_sensibilidad(
  datos_por_escenario_3semanas,
  incluir_asignatura = FALSE
)

# Interceptos aleatorios por estudiante y asignatura

modelos_3semanas_ID_Asignatura <- ajustar_modelos_sensibilidad(
  datos_por_escenario_3semanas,
  incluir_asignatura = TRUE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Sensibilidad: denominador alternativo
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Intercepto aleatorio por estudiante

modelos_denominador_ID <- ajustar_modelos_sensibilidad(
  datos_por_escenario_denominador,
  incluir_asignatura = FALSE
)

# Interceptos aleatorios por estudiante y asignatura

modelos_denominador_ID_Asignatura <- ajustar_modelos_sensibilidad(
  datos_por_escenario_denominador,
  incluir_asignatura = TRUE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.11. Diagnóstico de los modelos de sensibilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de la convergencia, singularidad
# y componentes de varianza de los modelos.

diagnosticar_modelos_sensibilidad <- function(
    modelos_ID,
    modelos_ID_Asignatura,
    escenario
) {
  
  tibble::tibble(
    Escenario = escenario,
    
    Semanas = as.numeric(names(modelos_ID)),
    
    Singular_ID = sapply(
      modelos_ID,
      lme4::isSingular
    ),
    
    Singular_ID_Asignatura = sapply(
      modelos_ID_Asignatura,
      lme4::isSingular
    ),
    
    AIC_ID = sapply(
      modelos_ID,
      AIC
    ),
    
    AIC_ID_Asignatura = sapply(
      modelos_ID_Asignatura,
      AIC
    ),
    
    Diferencia_AIC = AIC_ID - AIC_ID_Asignatura
  )
  
}

# Diagnóstico: cobertura temporal

diagnostico_3semanas <- diagnosticar_modelos_sensibilidad(
  modelos_3semanas_ID,
  modelos_3semanas_ID_Asignatura,
  "Al menos 3 semanas"
)

# Diagnóstico: denominador alternativo

diagnostico_denominador <- diagnosticar_modelos_sensibilidad(
  modelos_denominador_ID,
  modelos_denominador_ID_Asignatura,
  "Denominador por estudiante"
)

# Integración de los diagnósticos

diagnostico_sensibilidad <- dplyr::bind_rows(
  diagnostico_3semanas,
  diagnostico_denominador
)

print(diagnostico_sensibilidad, width = Inf)

# Componentes de varianza: cobertura temporal

lapply(
  modelos_3semanas_ID_Asignatura,
  function(m) {
    as.data.frame(lme4::VarCorr(m))
  }
)

# Componentes de varianza: denominador alternativo

lapply(
  modelos_denominador_ID_Asignatura,
  function(m) {
    as.data.frame(lme4::VarCorr(m))
  }
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.12. Estimaciones e intervalos de confianza de los análisis complementarios*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Resultados con intercepto por estudiante

resultados_3semanas_ID <- obtener_ic_sensibilidad(
  modelos_3semanas_ID,
  datos_por_escenario_3semanas
)

# Resultados con interceptos por estudiante y asignatura

resultados_3semanas_ID_Asignatura <- obtener_ic_sensibilidad(
  modelos_3semanas_ID_Asignatura,
  datos_por_escenario_3semanas
)

# Resultados con intercepto por estudiante

resultados_denominador_ID <- obtener_ic_sensibilidad(
  modelos_denominador_ID,
  datos_por_escenario_denominador
)

# Resultados con interceptos por estudiante y asignatura

resultados_denominador_ID_Asignatura <- obtener_ic_sensibilidad(
  modelos_denominador_ID_Asignatura,
  datos_por_escenario_denominador
)

# Resultados: intercepto por estudiante

resultados_sensibilidad_ID <- dplyr::bind_rows(
  
  resultados_3semanas_ID |>
    dplyr::mutate(
      Escenario = "Al menos 3 semanas"
    ),
  
  resultados_denominador_ID |>
    dplyr::mutate(
      Escenario = "Denominador por estudiante"
    )
  
) |>
  dplyr::relocate(Escenario)


# Resultados: interceptos por estudiante y asignatura

resultados_sensibilidad_ID_Asignatura <- dplyr::bind_rows(
  
  resultados_3semanas_ID_Asignatura |>
    dplyr::mutate(
      Escenario = "Al menos 3 semanas"
    ),
  
  resultados_denominador_ID_Asignatura |>
    dplyr::mutate(
      Escenario = "Denominador por estudiante"
    )
  
) |>
  dplyr::relocate(Escenario)


# Mostrar resultados

print(resultados_sensibilidad_ID, width = Inf)

print(resultados_sensibilidad_ID_Asignatura, width = Inf)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.13. Selección definitiva de los modelos de sensibilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Se seleccionan los modelos con interceptos
# aleatorios por estudiante y asignatura para
# los tres análisis de sensibilidad.


# Muestra completa

modelos_ic_bitacora_final <- modelos_ic_bitacora_ID_Asignatura

resultados_ic_bitacora <- resultados_ic_bitacora_ID_Asignatura


# Cobertura de al menos 3 semanas

modelos_3semanas_final <- modelos_3semanas_ID_Asignatura

resultados_3semanas <- resultados_3semanas_ID_Asignatura


# Denominador alternativo

modelos_denominador_final <- modelos_denominador_ID_Asignatura

resultados_denominador <- resultados_denominador_ID_Asignatura


# Resultados complementarios definitivos

resultados_sensibilidad <- resultados_sensibilidad_ID_Asignatura

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.14. Consolidación de los resultados de sensibilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resultados_sensibilidad_final <- dplyr::bind_rows(
  
  resultados_ic_bitacora |>
    dplyr::mutate(
      Escenario = "Muestra completa"
    ),
  
  resultados_sensibilidad
  
) |>
  dplyr::relocate(Escenario)

print(
  resultados_sensibilidad_final,
  width = Inf,
  n = Inf
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *08.15. Verificación final de los modelos seleccionados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

modelos_sensibilidad_final <- list(
  Completa = modelos_ic_bitacora_final,
  Cobertura = modelos_3semanas_final,
  Denominador = modelos_denominador_final
)

diagnostico_final_sensibilidad <- purrr::imap_dfr(modelos_sensibilidad_final, function(modelos, escenario) {
  
  purrr::imap_dfr(modelos, function(m, semanas) {
    
    varianzas <- as.data.frame(lme4::VarCorr(m))
    
    tibble::tibble(
      Escenario = escenario,
      Semanas = as.numeric(semanas),
      N = stats::nobs(m),
      Singular = lme4::isSingular(m),
      Convergencia = isTRUE(m@optinfo$conv$opt == 0) &&
        is.null(m@optinfo$conv$lme4$messages),
      Var_ID = varianzas$vcov[varianzas$grp == "ID"],
      Var_Asignatura = varianzas$vcov[
        varianzas$grp == "Asignatura"
      ],
      Var_Residual = sigma(m)^2
    )
    
  })
  
})

print(
  diagnostico_final_sensibilidad,
  width = Inf,
  n = Inf
)

# 09. Modelos de efectos mixtos ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.1. Preparación de los datos para los modelos mixtos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Construcción de las discrepancias y preparación
# de las variables explicativas utilizadas en los
# modelos de Encuesta--SCT y Bitácora--SCT.


# Variables utilizadas en Encuesta - SCT

variables_modelo_encuesta <- c(
  "Carga_Percibida_Encuesta",
  "Dificultad_Percibida_Encuesta",
  "Importancia_Percibida_Encuesta",
  "Motivacion_Percibida_Encuesta",
  "Dedicacion_Rendimiento_Encuesta",
  "Nota"
)


# Variables utilizadas en Bitácora - SCT

variables_modelo_bitacora <- c(
  variables_modelo_encuesta,
  "Semestre_Abrumador",
  "Tiempo_Insuficiente",
  "Estres_percibido",
  "Factor_Salud",
  "Responsabilidad_Cuidado",
  "Responsabilidad_Financiera",
  "Factor_Viaje",
  "Factor_Financiamiento",
  "Factor_Establecimiento_Escolar"
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.2. Selección de las observaciones para la modelación*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Selección de casos completos para garantizar
# que los modelos de una misma comparación
# utilicen las mismas observaciones.


datos_modelo_encuesta_ID <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Dif_Encuesta,
    Asignatura,
    all_of(variables_modelo_encuesta)
  ) |>
  tidyr::drop_na() |>
  droplevels()


datos_modelo_bitacora_ID <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Dif_Bitacora,
    Asignatura,
    all_of(variables_modelo_bitacora)
  ) |>
  tidyr::drop_na() |>
  droplevels()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.3. Modelos mixtos de las discrepancias Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Modelo perceptual: diagnóstico con ID

MME_Perceptual_diagnostico_ID <- lmerTest::lmer(
  Dif_Encuesta ~
    Carga_Percibida_Encuesta +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1 | ID) +
    (1 | Asignatura),
  data = datos_modelo_encuesta_ID,
  REML = FALSE
)


# Modelo perceptual

MME_Perceptual <- lmerTest::lmer(
  Dif_Encuesta ~
    Carga_Percibida_Encuesta +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1 | Asignatura),
  data = datos_modelo_encuesta_ID,
  REML = FALSE
)


# Modelo académico

MME_Academico <- update(
  MME_Perceptual,
  . ~ . + Nota
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.4. Modelos mixtos de las discrepancias Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Modelo perceptual: diagnóstico sin ID

MMB_Perceptual_Sin_ID <- lmerTest::lmer(
  Dif_Bitacora ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1 | Asignatura),
  data = datos_modelo_bitacora_ID,
  REML = FALSE
)


# Modelo perceptual

MMB_Perceptual <- lmerTest::lmer(
  Dif_Bitacora ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1 | ID) +
    (1 | Asignatura),
  data = datos_modelo_bitacora_ID,
  REML = FALSE
)


# Modelo académico

MMB_Academico <- update(
  MMB_Perceptual,
  . ~ . + Nota
)


# Modelo completo

MMB_Completo <- update(
  MMB_Academico,
  . ~ . +
    Factor_Salud +
    Responsabilidad_Cuidado +
    Responsabilidad_Financiera +
    Factor_Viaje +
    Factor_Financiamiento +
    Factor_Establecimiento_Escolar
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.5. Comparación y diagnóstico de los modelos mixtos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Comparación de los modelos candidatos y revisión
# de sus características de ajuste.


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Comparación de modelos Encuesta - SCT
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_MME <- anova(
  MME_Perceptual,
  MME_Academico
)

comparacion_MME


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Comparación de modelos Bitácora - SCT
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_MMB <- anova(
  MMB_Perceptual,
  MMB_Academico,
  MMB_Completo
)

comparacion_MMB


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Revisión conjunta de los modelos
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

modelos_mixtos <- list(
  MME_Diagnostico_ID = MME_Perceptual_diagnostico_ID,
  MME_Perceptual = MME_Perceptual,
  MME_Academico = MME_Academico,
  MMB_Diagnostico_Sin_ID = MMB_Perceptual_Sin_ID,
  MMB_Perceptual = MMB_Perceptual,
  MMB_Academico = MMB_Academico,
  MMB_Completo = MMB_Completo
)


revision_modelos <- do.call(
  rbind,
  lapply(names(modelos_mixtos), function(nombre) {
    
    modelo <- modelos_mixtos[[nombre]]
    
    data.frame(
      Modelo = nombre,
      N = nobs(modelo),
      AIC = AIC(modelo),
      BIC = BIC(modelo),
      LogLik = as.numeric(logLik(modelo)),
      Singular = isSingular(modelo),
      Columnas_Eliminadas = length(
        attr(getME(modelo, "X"), "col.dropped")
      ),
      Convergencia =
        isTRUE(modelo@optinfo$conv$opt == 0) &&
        is.null(modelo@optinfo$conv$lme4$messages)
    )
  })
)

print(revision_modelos, row.names = FALSE)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.6. Verificación de la compensación de las discrepancias Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de la suma de las discrepancias por
# estudiante después de seleccionar los casos
# completos utilizados en los modelos mixtos.


revision_compensacion_encuesta <- datos_modelo_encuesta_ID |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    N_Asignaturas = dplyr::n(),
    Suma_Discrepancias = sum(Dif_Encuesta),
    Media_Discrepancias = mean(Dif_Encuesta),
    .groups = "drop"
  )

summary(
  revision_compensacion_encuesta$Suma_Discrepancias
)

sum(
  abs(revision_compensacion_encuesta$Suma_Discrepancias) > 1e-8
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.7. Selección definitiva de los modelos mixtos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

MME_Final <- MME_Perceptual
MMB_Final <- MMB_Perceptual


# Verificación de los modelos seleccionados

stopifnot(
  
  nobs(MME_Final) == nrow(datos_modelo_encuesta_ID),
  
  nobs(MMB_Final) == nrow(datos_modelo_bitacora_ID),
  
  !lme4::isSingular(MME_Final),
  
  !lme4::isSingular(MMB_Final),
  
  isTRUE(MME_Final@optinfo$conv$opt == 0),
  
  isTRUE(MMB_Final@optinfo$conv$opt == 0),
  
  is.null(MME_Final@optinfo$conv$lme4$messages),
  
  is.null(MMB_Final@optinfo$conv$lme4$messages)
)

message("Modelos mixtos seleccionados correctamente")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.8. Resultados de los modelos mixtos seleccionados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estimación de los efectos fijos, intervalos de
# confianza, valores p ajustados mediante Holm
# y componentes de varianza.

summary(MME_Final)
summary(MMB_Final)


# Intervalos de confianza de los efectos fijos

confint(
  MME_Final,
  parm = "beta_",
  method = "Wald"
)

confint(
  MMB_Final,
  parm = "beta_",
  method = "Wald"
)


# Cantidad de estudiantes y asignaturas

dplyr::n_distinct(datos_modelo_encuesta_ID$ID)
dplyr::n_distinct(datos_modelo_encuesta_ID$Asignatura)

dplyr::n_distinct(datos_modelo_bitacora_ID$ID)
dplyr::n_distinct(datos_modelo_bitacora_ID$Asignatura)

# ajuste de Holm

tabla_coeficientes_mixtos <- function(modelo) {
  
  coeficientes <- as.data.frame(
    coef(summary(modelo))
  )
  
  coeficientes$Variable <- rownames(coeficientes)
  
  coeficientes <- coeficientes |>
    dplyr::filter(Variable != "(Intercept)")
  
  coeficientes$p_Holm <- p.adjust(
    coeficientes[["Pr(>|t|)"]],
    method = "holm"
  )
  
  coeficientes
}


coeficientes_MME <- tabla_coeficientes_mixtos(MME_Final)
coeficientes_MMB <- tabla_coeficientes_mixtos(MMB_Final)

coeficientes_MME
coeficientes_MMB

# Componentes de varianza

lapply(modelos_mixtos, VarCorr)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.9. Diagnóstico de los residuos y heterocedasticidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_diagnostico_mixto <- function(modelo) {
  
  data.frame(
    Ajustados = fitted(modelo),
    Residuos = residuals(modelo),
    Residuos_Estandarizados =
      residuals(modelo) / sigma(modelo)
  )
}

diagnostico_MME <- datos_diagnostico_mixto(MME_Final)
diagnostico_MMB <- datos_diagnostico_mixto(MMB_Final)


# Gráficos de residuos frente a valores ajustados

graficar_residuos_mixtos <- function(datos, titulo) {
  
  ggplot2::ggplot(
    datos,
    ggplot2::aes(
      x = Ajustados,
      y = Residuos_Estandarizados
    )
  ) +
    ggplot2::geom_point(alpha = 0.6) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::geom_smooth(
      method = "loess",
      formula = y ~ x,
      se = FALSE
    ) +
    ggplot2::labs(
      title = titulo,
      x = "Valores ajustados",
      y = "Residuos estandarizados"
    ) +
    ggplot2::theme_minimal()
}

graficar_residuos_mixtos(
  diagnostico_MME,
  "Encuesta-SCT"
)

graficar_residuos_mixtos(
  diagnostico_MMB,
  "Bitácora-SCT"
)

graficar_escala_localizacion <- function(datos, titulo) {
  
  ggplot2::ggplot(
    datos,
    ggplot2::aes(
      x = Ajustados,
      y = sqrt(abs(Residuos_Estandarizados))
    )
  ) +
    ggplot2::geom_point(alpha = 0.6) +
    ggplot2::geom_smooth(
      method = "loess",
      formula = y ~ x,
      se = FALSE
    ) +
    ggplot2::labs(
      title = titulo,
      x = "Valores ajustados",
      y = "Raíz del valor absoluto del residuo estandarizado"
    ) +
    ggplot2::theme_minimal()
}

graficar_escala_localizacion(
  diagnostico_MME,
  "Encuesta-SCT"
)

graficar_escala_localizacion(
  diagnostico_MMB,
  "Bitácora-SCT"
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.10. Intervalos de confianza bootstrap de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estimación de intervalos de confianza mediante
# 2000 réplicas bootstrap agrupadas por estudiante,
# conservando la estructura de dependencia de las
# observaciones correspondientes a un mismo individuo.


set.seed(10403)

ids_encuesta <- unique(
  datos_modelo_encuesta_ID$ID
)

n_ids <- length(ids_encuesta)

n_boot <- 2000

nombres_coef <- names(
  fixef(MME_Final)
)

bootstrap_MME <- replicate(n_boot, {
  
  ids_muestra <- sample(
    ids_encuesta,
    size = n_ids,
    replace = TRUE
  )
  
  datos_boot <- dplyr::bind_rows(
    lapply(seq_along(ids_muestra), function(i) {
      
      datos_modelo_encuesta_ID |>
        dplyr::filter(ID == ids_muestra[i]) |>
        dplyr::mutate(ID_boot = i)
      
    })
  )
  
  modelo_boot <- tryCatch(
    suppressMessages(
      update(
        MME_Final,
        data = datos_boot
      )
    ),
    error = function(e) NULL
  )
  
  resultado <- setNames(
    rep(NA_real_, length(nombres_coef)),
    nombres_coef
  )
  
  if (!is.null(modelo_boot)) {
    
    coef_boot <- fixef(modelo_boot)
    
    resultado[names(coef_boot)] <- coef_boot
  }
  
  resultado
})

# Intervalos de confianza bootstrap

IC_bootstrap_MME <- t(
  apply(
    bootstrap_MME,
    1,
    quantile,
    probs = c(0.025, 0.975),
    na.rm = TRUE
  )
)

colnames(IC_bootstrap_MME) <- c(
  "IC95_Inferior",
  "IC95_Superior"
)

IC_bootstrap_MME

# Cantidad de estimaciones válidas

rowSums(is.finite(bootstrap_MME))

# Cantidad de remuestras con todos los
# coeficientes disponibles

sum(
  apply(
    is.finite(bootstrap_MME),
    2,
    all
  )
)

tabla_bootstrap_MME <- data.frame(
  Variable = nombres_coef,
  Beta = fixef(MME_Final),
  IC95_Wald_Inferior = confint(
    MME_Final,
    parm = "beta_",
    method = "Wald"
  )[, 1],
  IC95_Wald_Superior = confint(
    MME_Final,
    parm = "beta_",
    method = "Wald"
  )[, 2],
  IC95_Boot_Inferior = IC_bootstrap_MME[, 1],
  IC95_Boot_Superior = IC_bootstrap_MME[, 2]
)

tabla_bootstrap_MME

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.11. Intervalos bootstrap ajustados por comparaciones múltiples*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Construcción de intervalos de confianza bootstrap
# mediante el ajuste de Bonferroni, considerando
# el número de predictores del modelo seleccionado.


coef_boot_predictores <- bootstrap_MME[
  rownames(bootstrap_MME) != "(Intercept)",
  ,
  drop = FALSE
]

alpha <- 0.05

n_predictores <- nrow(coef_boot_predictores)

alpha_ajustado <- alpha / n_predictores

IC_bootstrap_MME_ajustado <- t(
  apply(
    coef_boot_predictores,
    1,
    quantile,
    probs = c(
      alpha_ajustado / 2,
      1 - alpha_ajustado / 2
    ),
    na.rm = TRUE
  )
)

colnames(IC_bootstrap_MME_ajustado) <- c(
  "IC_Inferior_Ajustado",
  "IC_Superior_Ajustado"
)

IC_bootstrap_MME_ajustado

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.12. Sensibilidad a la heterocedasticidad de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación complementaria de la sensibilidad
# de los resultados a la especificación de la
# varianza residual.
#
# Se compara un modelo con varianza residual
# constante y un modelo con varianza residual
# dependiente del predictor lineal estandarizado.


datos_hetero_bitacora <- datos_modelo_bitacora_ID |>
  dplyr::mutate(
    Predictor_Lineal = as.numeric(
      predict(
        MMB_Final,
        re.form = NA
      )
    ),
    Predictor_Lineal_Escalado = as.numeric(
      scale(Predictor_Lineal)
    )
  )


# Modelo de referencia: varianza constante

MMB_Homocedastico <- glmmTMB::glmmTMB(
  formula = formula(MMB_Final),
  data = datos_hetero_bitacora,
  family = gaussian(),
  dispformula = ~ 1,
  REML = FALSE
)


# Modelo alternativo: varianza no constante

MMB_Heterocedastico <- glmmTMB::glmmTMB(
  formula = formula(MMB_Final),
  data = datos_hetero_bitacora,
  family = gaussian(),
  dispformula = ~ Predictor_Lineal_Escalado,
  REML = FALSE
)

# Comparación de los modelos

AIC(
  MMB_Homocedastico,
  MMB_Heterocedastico
)

BIC(
  MMB_Homocedastico,
  MMB_Heterocedastico
)


# Resultados del modelo alternativo

summary(MMB_Heterocedastico)


# Diagnóstico de convergencia

data.frame(
  Modelo = c(
    "Homocedastico",
    "Heterocedastico"
  ),
  N = c(
    nobs(MMB_Homocedastico),
    nobs(MMB_Heterocedastico)
  ),
  Convergencia = c(
    MMB_Homocedastico$fit$convergence,
    MMB_Heterocedastico$fit$convergence
  ),
  Hessiano_Positivo = c(
    MMB_Homocedastico$sdr$pdHess,
    MMB_Heterocedastico$sdr$pdHess
  )
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.13. Comparación de los efectos fijos bajo heterocedasticidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

extraer_coeficientes_TMB <- function(modelo) {
  
  tabla <- as.data.frame(
    summary(modelo)$coefficients$cond
  )
  
  tabla$Variable <- rownames(tabla)
  
  tabla |>
    dplyr::filter(Variable != "(Intercept)") |>
    dplyr::transmute(
      Variable,
      Beta = Estimate,
      SE = `Std. Error`,
      IC_Inferior = Beta - qnorm(0.975) * SE,
      IC_Superior = Beta + qnorm(0.975) * SE,
      p = `Pr(>|z|)`,
      p_Holm = p.adjust(p, method = "holm")
    )
}


coef_homocedastico <- extraer_coeficientes_TMB(
  MMB_Homocedastico
)

coef_heterocedastico <- extraer_coeficientes_TMB(
  MMB_Heterocedastico
)


comparacion_heterocedasticidad <- dplyr::left_join(
  coef_homocedastico,
  coef_heterocedastico,
  by = "Variable",
  suffix = c("_Homo", "_Hetero")
) |>
  dplyr::mutate(
    Cambio_Beta = Beta_Hetero - Beta_Homo,
    Cambio_Signo = sign(Beta_Homo) != sign(Beta_Hetero),
    Significativo_Homo = p_Holm_Homo < 0.05,
    Significativo_Hetero = p_Holm_Hetero < 0.05
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.14. Diagnóstico de los modelos de sensibilidad a la heterocedasticidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Construcción de los diagnósticos mediante
# residuos de Pearson para ambos modelos.

datos_diagnostico_TMB <- function(modelo) {
  
  data.frame(
    Ajustados = fitted(modelo),
    
    Residuos_Estandarizados = residuals(
      modelo,
      type = "pearson"
    )
  )
}

diagnostico_MMB_Homo <- datos_diagnostico_TMB(
  MMB_Homocedastico
)

diagnostico_MMB_Hetero <- datos_diagnostico_TMB(
  MMB_Heterocedastico
)

# Diagnósticos del modelo homocedástico

graficar_residuos_mixtos(
  diagnostico_MMB_Homo,
  "Varianza constante"
)

graficar_escala_localizacion(
  diagnostico_MMB_Homo,
  "Varianza constante"
)

# Diagnósticos del modelo heterocedástico

graficar_residuos_mixtos(
  diagnostico_MMB_Hetero,
  "Varianza no constante"
)

graficar_escala_localizacion(
  diagnostico_MMB_Hetero,
  "Varianza no constante"
)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.15. Gráficos de diagnóstico de sensibilidad a la heterocedasticidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ggplot2::ggsave(
  "Residuos_Bitacora_Homocedastico.png",
  path = ruta_figuras,
  plot = graficar_residuos_mixtos(diagnostico_MMB_Homo, "Varianza constante"),
  width = 7, height = 5, dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  "Escala_Bitacora_Homocedastico.png",
  path = ruta_figuras,
  plot = graficar_escala_localizacion(diagnostico_MMB_Homo, "Varianza constante"),
  width = 7, height = 5, dpi = 300,
  bg = "white"
)

# Gráficos del modelo heterocedástico

ggplot2::ggsave(
  "Residuos_Bitacora_Heterocedastico.png",
  path = ruta_figuras,
  plot = graficar_residuos_mixtos(diagnostico_MMB_Hetero, "Varianza no constante"),
  width = 7, height = 5, dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  "Escala_Bitacora_Heterocedastico.png",
  path = ruta_figuras,
  plot = graficar_escala_localizacion(diagnostico_MMB_Hetero, "Varianza no constante"),
  width = 7, height = 5, dpi = 300,
  bg = "white"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.16. Gráficos de residuos de los modelos mixtos seleccionados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

library(ggplot2)

grafico_residuos_mixto <- function(modelo, titulo) {
  
  datos <- data.frame(
    Ajustados = fitted(modelo),
    Residuos = residuals(
      modelo,
      type = "pearson",
      scaled = TRUE
    )
  )
  
  ggplot(datos, aes(x = Ajustados, y = Residuos)) +
    geom_point(alpha = 0.6, size = 2) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "red"
    ) +
    geom_smooth(
      method = "loess",
      formula = y ~ x,
      se = FALSE,
      color = "blue"
    ) +
    labs(
      title = titulo,
      x = "Valores ajustados",
      y = "Residuos estandarizados"
    ) +
    theme_bw(base_size = 12)
}


Residuos_MME <- grafico_residuos_mixto(
  MME_Final,
  "Residuos frente a valores ajustados: Encuesta-SCT"
)

Residuos_MMB <- grafico_residuos_mixto(
  MMB_Final,
  "Residuos frente a valores ajustados: Bitácora-SCT"
)

Residuos_MME
Residuos_MMB

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.17. Gráficos Q-Q de los modelos mixtos seleccionados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

grafico_qq_mixto <- function(modelo, titulo) {
  
  datos <- data.frame(
    Residuos = residuals(
      modelo,
      type = "pearson",
      scaled = TRUE
    )
  )
  
  ggplot(datos, aes(sample = Residuos)) +
    stat_qq(alpha = 0.6, size = 2) +
    stat_qq_line(
      color = "red",
      linetype = "dashed"
    ) +
    labs(
      title = titulo,
      x = "Cuantiles teóricos",
      y = "Cuantiles observados"
    ) +
    theme_bw(base_size = 12)
}


QQ_MME <- grafico_qq_mixto(
  MME_Final,
  "Gráfico Q-Q: Encuesta-SCT"
)

QQ_MMB <- grafico_qq_mixto(
  MMB_Final,
  "Gráfico Q-Q: Bitácora-SCT"
)

QQ_MME
QQ_MMB

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.18. Gráfico de coeficientes del modelo Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

etiquetas_variables <- c(
  Carga_Percibida_Encuesta = "Carga percibida",
  Dificultad_Percibida_Encuesta = "Dificultad percibida",
  Importancia_Percibida_Encuesta = "Importancia percibida",
  Motivacion_Percibida_Encuesta = "Motivación percibida",
  Dedicacion_Rendimiento_Encuesta = "Dedicación/Rendimiento",
  Semestre_Abrumador = "Semestre abrumador",
  Tiempo_Insuficiente = "Tiempo insuficiente",
  Estres_percibido = "Estrés percibido"
)


datos_grafico_MME <- tabla_bootstrap_MME |>
  dplyr::filter(Variable != "(Intercept)") |>
  dplyr::mutate(
    IC_Ajustado_Inferior =
      IC_bootstrap_MME_ajustado[Variable, 1],
    
    IC_Ajustado_Superior =
      IC_bootstrap_MME_ajustado[Variable, 2],
    
    Variable = unname(etiquetas_variables[Variable]),
    
    Variable = factor(
      Variable,
      levels = rev(Variable)
    )
  )

Coeficientes_MME <- ggplot(
  datos_grafico_MME,
  aes(x = Beta, y = Variable)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "black"
  ) +
  geom_segment(
    aes(
      x = IC_Ajustado_Inferior,
      xend = IC_Ajustado_Superior,
      yend = Variable,
      color = "IC ajustado por Bonferroni"
    ),
    linewidth = 1.2
  ) +
  geom_segment(
    aes(
      x = IC95_Boot_Inferior,
      xend = IC95_Boot_Superior,
      yend = Variable,
      color = "IC bootstrap 95 %"
    ),
    linewidth = 2
  ) +
  geom_point(
    size = 3,
    color = "black"
  ) +
  scale_color_manual(
    values = c(
      "IC bootstrap 95 %" = "#2166AC",
      "IC ajustado por Bonferroni" = "#969696"
    )
  ) +
  labs(
    title = "Coeficientes del modelo perceptual Encuesta-SCT",
    x = "Coeficiente estimado (horas semanales)",
    y = NULL,
    color = NULL
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

Coeficientes_MME

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *09.19. Gráfico de coeficientes del modelo Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

IC_Wald_MMB <- confint(
  MMB_Final,
  parm = "beta_",
  method = "Wald"
)


datos_grafico_MMB <- coeficientes_MMB |>
  dplyr::mutate(
    IC_Inferior = IC_Wald_MMB[Variable, 1],
    
    IC_Superior = IC_Wald_MMB[Variable, 2],
    
    Variable = unname(etiquetas_variables[Variable]),
    
    Variable = factor(
      Variable,
      levels = rev(Variable)
    )
  )


Coeficientes_MMB <- ggplot(
  datos_grafico_MMB,
  aes(x = Estimate, y = Variable)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "black"
  ) +
  geom_segment(
    aes(
      x = IC_Inferior,
      xend = IC_Superior,
      yend = Variable
    ),
    linewidth = 1.2,
    color = "#2166AC"
  ) +
  geom_point(
    size = 3,
    color = "black"
  ) +
  labs(
    title = "Coeficientes del modelo perceptual Bitácora-SCT",
    subtitle = "Intervalos de confianza de Wald del 95 %",
    x = "Coeficiente estimado (horas semanales)",
    y = NULL
  ) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank()
  )

Coeficientes_MMB

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Exportación de gráficos
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Exportación de gráficos en formato PNG
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

graficos_mixtos <- list(
  Residuos_MME = Residuos_MME,
  Residuos_MMB = Residuos_MMB,
  QQ_MME = QQ_MME,
  QQ_MMB = QQ_MMB,
  Coeficientes_MME = Coeficientes_MME,
  Coeficientes_MMB = Coeficientes_MMB
)

dir.create(
  file.path(
    ruta_figuras,
    "Graficos_Modelos_Mixtos"
  ),
  recursive = TRUE,
  showWarnings = FALSE
)

for (nombre in names(graficos_mixtos)) {
  
  ggsave(
    filename = paste0(
      "Graficos_Modelos_Mixtos/",
      nombre,
      ".png"
    ),
    path = ruta_figuras,
    plot = graficos_mixtos[[nombre]],
    width = 9,
    height = 5,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}


# 10. Modelos predictivos ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.1. Configuración de los métodos predictivos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Definición de los métodos de regresión evaluados
# y de aquellos que requieren preprocesamiento
# mediante centrado y escalado de los predictores.


metodos <- c(
  "lm",
  "glmnet",
  "rf",
  "svmRadial",
  "ridge",
  "pls",
  "pcr",
  "knn",
  "ranger",     
  "gbm",       
  "cubist",     
  "earth"       
)

modelos_escalados <- c(
    "knn",
    "svmRadial",
    "glmnet",
    "ridge",
    "pls",
    "pcr"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.2. Funciones de entrenamiento y evaluación predictiva*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Definición de las métricas de desempeño,
# configuración de la validación cruzada agrupada
# por estudiante y entrenamiento de los modelos.


metricas_personalizadas <- function(data, lev = NULL, model = NULL) {
  
  set.seed(10403)
  
  obs  <- data$obs
  pred <- data$pred
  
  RMSE <- sqrt(
    mean((obs - pred)^2, na.rm = TRUE)
  )
  
  MAE <- mean(
    abs(obs - pred),
    na.rm = TRUE)
  
  # R2 basado en suma de cuadrados
  SSE <- sum(
    (obs - pred)^2,
    na.rm = TRUE)
  
  SST <- sum(
    (obs - mean(obs, na.rm = TRUE))^2,
    na.rm = TRUE)
  
  R2_SSE <- 1 - SSE / SST
  
  c(
    RMSE = RMSE,
    MAE = MAE,
    R2_SSE = R2_SSE)
}
entrenar_modelo <- function(datos){
  # Quitar los vacíos
  datos <- na.omit(datos)
  #Semilla
  set.seed(10403)
  # Generar los estudiantes
  folds <- groupKFold(
    group = datos$ID,
    k = 10)
  # Entrenamiento
  control <- trainControl(
    method = "cv",
    number = 10,
    index = folds,
    summaryFunction = metricas_personalizadas,
    savePredictions = "final")
  return(control)
}
evaluar_modelo <- function(datos, objetivos, metodo, control){
  
  set.seed(10403)
  
  datos <- na.omit(datos)
  
  datos_modelo <- datos |>
    dplyr::select(-ID)
  
  formula_modelo <- as.formula(
    paste(objetivos, "~ .")
  )
  # Entrenamiento
  
  modelo <- tryCatch({
    
    # Ranger
    if(metodo == "ranger"){
      
      p <- datos_modelo |>
        dplyr::select(
          -dplyr::all_of(objetivos)
        ) |>
        ncol()
      
      grid_ranger <- expand.grid(
        mtry = seq_len(min(3, p)),
        splitrule = "variance",
        min.node.size = c(5, 10)
      )
      
      train(
        formula_modelo,
        data = datos_modelo,
        method = metodo,
        trControl = control,
        metric = "RMSE",
        tuneGrid = grid_ranger,
        preProcess = c("nzv")
      )
      
      # Modelos escalados
    } else if(metodo %in% modelos_escalados){
      
      train(
        formula_modelo,
        data = datos_modelo,
        method = metodo,
        trControl = control,
        metric = "RMSE",
        preProcess = c(
          "nzv",
          "center",
          "scale"
        )
      )
      
      # Resto de modelos
    } else {
      
      train(
        formula_modelo,
        data = datos_modelo,
        method = metodo,
        trControl = control,
        metric = "RMSE",
        preProcess = c("nzv")
      )
    }
    
  }, error = function(e){
    
    message("Error en ", metodo)
    message(conditionMessage(e))
    
    return(NULL)
  })
  # Si el modelo falla
  if(is.null(modelo)){
    
    return(
      list(
        metodo = metodo,
        algoritmo = NULL,
        datos = datos_modelo,
        objetivo = objetivos,
        
        metricas = data.frame(
          Metodo = metodo,
          
          RMSE = NA_real_,
          RMSE_SD = NA_real_,
          
          MAE = NA_real_,
          MAE_SD = NA_real_,
          
          R2 = NA_real_,
          R2_SD = NA_real_
        )
      )
    )
  }
  # Métricas
  
  metricas <- data.frame(
    
    Metodo = metodo,
    
    RMSE = mean(
      modelo$resample$RMSE,
      na.rm = TRUE
    ),
    
    RMSE_SD = sd(
      modelo$resample$RMSE,
      na.rm = TRUE
    ),
    
    MAE = mean(
      modelo$resample$MAE,
      na.rm = TRUE
    ),
    
    MAE_SD = sd(
      modelo$resample$MAE,
      na.rm = TRUE
    ),
    
    R2 = mean(
      modelo$resample$R2_SSE,
      na.rm = TRUE
    ),
    
    R2_SD = sd(
      modelo$resample$R2_SSE,
      na.rm = TRUE
    )
  )

  # Entrega
  
  return(
    list(
      metodo = metodo,
      algoritmo = modelo,
      datos = datos_modelo,
      objetivo = objetivos,
      metricas = metricas
    )
  )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.3. Construcción del modelo de referencia*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# El modelo de referencia utiliza la media de
# la variable objetivo calculada exclusivamente
# sobre las observaciones de entrenamiento de
# cada partición de validación cruzada.

calcular_baseline <- function(datos, objetivo, control){
  
  set.seed(10403)
  
  datos <- na.omit(datos)
  
  resultados <- lapply(
    seq_along(control$index),
    function(i){
      
      indices_train <- control$index[[i]]
      
      indices_test <- setdiff(
        seq_len(nrow(datos)),
        indices_train
      )
      
      # IMPORTANTE:
      # [[objetivo]] devuelve un vector
      y_train <- datos[[objetivo]][indices_train]
      y_test  <- datos[[objetivo]][indices_test]
      
      media_train <- mean(
        y_train,
        na.rm = TRUE
      )
      
      pred_baseline <- rep(
        media_train,
        length(y_test)
      )
      
      # RMSE
      RMSE <- sqrt(
        mean(
          (y_test - pred_baseline)^2,
          na.rm = TRUE
        )
      )
      
      # MAE
      MAE <- mean(
        abs(y_test - pred_baseline),
        na.rm = TRUE
      )
      
      # R2 basado en SSE/SST
      SSE <- sum(
        (y_test - pred_baseline)^2,
        na.rm = TRUE
      )
      
      SST <- sum(
        (y_test - mean(y_test, na.rm = TRUE))^2,
        na.rm = TRUE
      )
      
      R2 <- ifelse(
        SST == 0,
        NA_real_,
        1 - SSE / SST
      )
      
      data.frame(
        Fold = i,
        RMSE = RMSE,
        MAE = MAE,
        R2 = R2
      )
    }
  ) |>
    dplyr::bind_rows()
  
  resultados
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.4. Recuperación de predicciones y cálculo de métricas de desempeño*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Recuperación de las predicciones correspondientes
# a los hiperparámetros seleccionados y comparación
# del desempeño predictivo con el modelo de referencia.

recuperar_predicciones <- function(resultado, datos, objetivo) {
  
  modelo <- resultado$algoritmo
  
  if (is.null(modelo)) {
    stop("El modelo no se encuentra disponible: ", resultado$metodo)
  }
  
  datos <- na.omit(datos)
  
  predicciones <- modelo$pred
  
  if (is.null(predicciones)) {
    stop("No existen predicciones guardadas: ", resultado$metodo)
  }
  
  # Conservar los hiperparámetros seleccionados
  for (parametro in names(modelo$bestTune)) {
    
    predicciones <- predicciones[
      predicciones[[parametro]] ==
        modelo$bestTune[[parametro]],
      ,
      drop = FALSE
    ]
  }
  
  # Recuperar las particiones originales
  indices <- modelo$control$index
  
  referencia <- dplyr::bind_rows(
    lapply(names(indices), function(particion) {
      
      indices_train <- indices[[particion]]
      
      indices_test <- setdiff(
        seq_len(nrow(datos)),
        indices_train
      )
      
      media_train <- mean(
        datos[[objetivo]][indices_train]
      )
      
      data.frame(
        Resample = particion,
        rowIndex = indices_test,
        Observado = datos[[objetivo]][indices_test],
        Pred_Referencia = media_train
      )
    })
  )
  
  predicciones <- predicciones |>
    dplyr::select(
      Resample,
      rowIndex,
      obs,
      pred
    )
  
  # Comprobar que existe una predicción por observación
  stopifnot(
    !anyDuplicated(predicciones[c("Resample", "rowIndex")]),
    !anyDuplicated(referencia[c("Resample", "rowIndex")]),
    nrow(predicciones) == nrow(referencia)
  )
  
  predicciones <- referencia |>
    dplyr::left_join(
      predicciones,
      by = c("Resample", "rowIndex")
    )
  
  # Verificar correspondencia y cobertura
  stopifnot(
    all(is.finite(predicciones$pred)),
    all(is.finite(predicciones$obs)),
    all(is.finite(predicciones$Pred_Referencia)),
    isTRUE(all.equal(
      predicciones$Observado,
      predicciones$obs
    ))
  )
  
  predicciones
}
calcular_metricas_corregidas <- function(resultado, datos, objetivo) {
  
  predicciones <- recuperar_predicciones(
    resultado,
    datos,
    objetivo
  )
  
  # Métricas globales
  
  SSE <- sum(
    (predicciones$obs - predicciones$pred)^2
  )
  
  SSE_Referencia <- sum(
    (predicciones$obs -
       predicciones$Pred_Referencia)^2
  )
  
  RMSE <- sqrt(
    mean(
      (predicciones$obs - predicciones$pred)^2
    )
  )
  
  MAE <- mean(
    abs(predicciones$obs - predicciones$pred)
  )
  
  RMSE_Referencia <- sqrt(
    mean(
      (predicciones$obs -
         predicciones$Pred_Referencia)^2
    )
  )
  
  MAE_Referencia <- mean(
    abs(
      predicciones$obs -
        predicciones$Pred_Referencia
    )
  )
  
  R2 <- ifelse(
    SSE_Referencia > 0,
    1 - SSE / SSE_Referencia,
    NA_real_
  )
  
  Mejora_RMSE <- ifelse(
    RMSE_Referencia > 0,
    100 * (1 - RMSE / RMSE_Referencia),
    NA_real_
  )
  
  # Métricas por partición
  
  metricas_fold <- predicciones |>
    dplyr::group_by(Resample) |>
    dplyr::summarise(
      
      N = dplyr::n(),
      
      RMSE = sqrt(
        mean((obs - pred)^2)
      ),
      
      MAE = mean(
        abs(obs - pred)
      ),
      
      SSE = sum(
        (obs - pred)^2
      ),
      
      SSE_Referencia = sum(
        (obs - Pred_Referencia)^2
      ),
      
      RMSE_Referencia = sqrt(
        mean((obs - Pred_Referencia)^2)
      ),
      
      .groups = "drop"
      
    ) |>
    dplyr::mutate(
      
      R2 = ifelse(
        SSE_Referencia > 0,
        1 - SSE / SSE_Referencia,
        NA_real_
      )
      
    )
  
  # Entrega de resultados
  
  data.frame(
    
    Metodo = resultado$metodo,
    
    N = nrow(predicciones),
    
    Particiones = nrow(metricas_fold),
    
    RMSE = RMSE,
    
    RMSE_Media = mean(metricas_fold$RMSE),
    
    RMSE_SD = sd(metricas_fold$RMSE),
    
    MAE = MAE,
    
    MAE_SD = sd(metricas_fold$MAE),
    
    R2 = R2,
    
    R2_SD = sd(
      metricas_fold$R2,
      na.rm = TRUE
    ),
    
    RMSE_Referencia = RMSE_Referencia,
    
    RMSE_Referencia_SD = sd(
      metricas_fold$RMSE_Referencia
    ),
    
    MAE_Referencia = MAE_Referencia,
    
    Mejora_RMSE = Mejora_RMSE
    
  )
}
comparar_modelos_corregidos <- function(resultados, datos, objetivo) {
  
  dplyr::bind_rows(
    
    lapply(
      resultados,
      function(resultado) {
        
        calcular_metricas_corregidas(
          resultado,
          datos,
          objetivo
        )
        
      }
    )
    
  ) |>
    dplyr::arrange(RMSE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.5. Funciones para evaluar la estabilidad predictiva*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Comparación pareada del RMSE de cada modelo
# respecto del modelo de referencia dentro
# de las mismas particiones de validación cruzada.
#
# Una diferencia negativa indica un menor RMSE
# respecto del modelo de referencia.

calcular_diferencias_pareadas <- function(resultado, datos, objetivo) {
  
  predicciones <- recuperar_predicciones(
    resultado,
    datos,
    objetivo
  )
  
  predicciones |>
    dplyr::group_by(Resample) |>
    dplyr::summarise(
      
      N = dplyr::n(),
      
      RMSE_Algoritmo = sqrt(
        mean((obs - pred)^2)
      ),
      
      RMSE_Referencia = sqrt(
        mean((obs - Pred_Referencia)^2)
      ),
      
      .groups = "drop"
      
    ) |>
    dplyr::mutate(
      
      Metodo = resultado$metodo,
      
      Diferencia_RMSE = RMSE_Algoritmo -
        RMSE_Referencia
      
    ) |>
    dplyr::relocate(Metodo)
}
resumir_diferencias_pareadas <- function(resultados, datos, objetivo) {
  
  diferencias <- dplyr::bind_rows(
    
    lapply(
      resultados,
      function(resultado) {
        
        calcular_diferencias_pareadas(
          resultado,
          datos,
          objetivo
        )
        
      }
    )
    
  )
  
  resumen <- diferencias |>
    dplyr::group_by(Metodo) |>
    dplyr::summarise(
      
      Particiones = dplyr::n(),
      
      Diferencia_Media = mean(Diferencia_RMSE),
      
      Diferencia_SD = sd(Diferencia_RMSE),
      
      Particiones_Mejora = sum(
        Diferencia_RMSE < 0
      ),
      
      Particiones_Empate = sum(
        Diferencia_RMSE == 0
      ),
      
      Particiones_Empeora = sum(
        Diferencia_RMSE > 0
      ),
      
      Porcentaje_Mejora = 100 *
        Particiones_Mejora / Particiones,
      
      .groups = "drop"
      
    ) |>
    dplyr::arrange(Diferencia_Media)
  
  return(
    list(
      diferencias = diferencias,
      resumen = resumen
    )
  )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.6. Preparación general de los datos predictivos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# El algoritmo XGBoost no pudo ser evaluado debido a una incompatibilidad entre la versión del paquete xgboost y la implementación del método xgbTree del paquete caret, produciendo el error ALTLIST classes must provide a Set_elt method. No corresponde a un problema de los datos utilizados, sino a una incompatibilidad entre dependencias del entorno de ejecución.

# Construcción de variables indicadoras para
# el análisis predictivo de las discrepancias.

tabla_Dif <- dummy_columns(
  tabla_completa_2,
  select_columns = c_dummys,
  remove_selected_columns = TRUE,
  remove_first_dummy = TRUE
)

names(tabla_Dif) <- gsub(
  "^(Factor_Viaje|Factor_Responsabilidad|Factor_Financiamiento|Factor_Establecimiento_Escolar)",
  "\\1_",
  names(tabla_Dif))

# Abrevia los nombres que son demasiados largos
names(tabla_Dif) <- avreviacion(names(tabla_Dif))
# remplaza los espacios con "_"
names(tabla_Dif) <- gsub("\\s+", "_", names(tabla_Dif))

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.7. Preparación de los datos predictivos de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_modelo_encuesta <- dummy_columns(
  tabla_completa_2,
  select_columns = c_dummys,
  remove_selected_columns = TRUE,
  remove_first_dummy = TRUE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.8. Selección de predictores y escenarios de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Construcción del escenario principal y del
# escenario de sensibilidad sin las variables
# perceptivas asociadas a las asignaturas.


datos_base_encuesta <- datos_modelo_encuesta |>
  dplyr::select(
    -c(
      Carga_academica_efectiva,
      Carga_Declarada_Encuesta,
      Carga_Declarada_Bitacora,
      Dif_Bitacora,
      Horas_Totales,
      Semanas_Registradas,
      Nivel
    )
  ) |>
  dplyr::select(
    -Semestre_Abrumador,
    -Tiempo_Insuficiente,
    -Estres_percibido
  ) |>
  dplyr::filter(!is.na(Dif_Encuesta))

datos_base_encuesta <- datos_base_encuesta |>
  dplyr::select(
    -dplyr::starts_with("Factor_Responsabilidad_")
  )

datos_base_encuesta <- datos_base_encuesta |>
  tidyr::drop_na()

datos_completo_encuesta <- datos_base_encuesta

datos_sensibilidad <- datos_base_encuesta |>
  dplyr::select(
    -Carga_Percibida_Encuesta,
    -Dificultad_Percibida_Encuesta,
    -Importancia_Percibida_Encuesta,
    -Motivacion_Percibida_Encuesta,
    -Dedicacion_Rendimiento_Encuesta
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.9. Configuración de la validación cruzada de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Generación de particiones agrupadas por estudiante,
# compartidas entre el escenario principal y el
# escenario de sensibilidad.


control_encuesta <- entrenar_modelo(datos_completo_encuesta)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.10. Entrenamiento del escenario principal de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_Dif_Encuesta <- setNames(
  lapply(
    metodos,
    \(x) evaluar_modelo(
      datos_completo_encuesta,
      "Dif_Encuesta",
      x,
      control_encuesta
    )
  ),
  metodos
)

comparacion_corregida_encuesta <-
  comparar_modelos_corregidos(
    resultados = comparacion_Dif_Encuesta,
    datos = datos_completo_encuesta,
    objetivo = "Dif_Encuesta"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.11. Entrenamiento del escenario de sensibilidad de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_Dif_Encuesta_sensibilidad <- setNames(
  lapply(
    metodos,
    \(x) evaluar_modelo(
      datos_sensibilidad,
      "Dif_Encuesta",
      x,
      control_encuesta
    )
  ),
  metodos
)

comparacion_corregida_sensibilidad_encuesta <-
  comparar_modelos_corregidos(
    resultados = comparacion_Dif_Encuesta_sensibilidad,
    datos = datos_sensibilidad,
    objetivo = "Dif_Encuesta"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.12. Resultados del desempeño predictivo de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_corregida_encuesta
comparacion_corregida_sensibilidad_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.13. Evaluación de la estabilidad predictiva de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

estabilidad_encuesta <- resumir_diferencias_pareadas(
  resultados = comparacion_Dif_Encuesta,
  datos = datos_completo_encuesta,
  objetivo = "Dif_Encuesta"
)

estabilidad_encuesta$resumen

estabilidad_sensibilidad_encuesta <-
  resumir_diferencias_pareadas(
    resultados = comparacion_Dif_Encuesta_sensibilidad,
    datos = datos_sensibilidad,
    objetivo = "Dif_Encuesta"
  )

estabilidad_sensibilidad_encuesta$resumen


comprobar_particiones <- function(estabilidad) {
  
  estabilidad$diferencias |>
    dplyr::group_by(Resample) |>
    dplyr::summarise(
      
      Algoritmos = dplyr::n_distinct(Metodo),
      
      N_Distintos = dplyr::n_distinct(N),
      
      Referencias_Distintas = dplyr::n_distinct(
        RMSE_Referencia
      ),
      
      .groups = "drop"
      
    )
}

comprobar_particiones(estabilidad_encuesta)

comprobar_particiones(
  estabilidad_sensibilidad_encuesta
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.14. Preparación de los datos predictivos de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_modelo_bitacora <- dummy_columns(
  tabla_completa_2,
  select_columns = c_dummys,
  remove_selected_columns = TRUE,
  remove_first_dummy = TRUE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.15. Selección de predictores y escenarios de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Construcción del escenario principal y del
# escenario de sensibilidad sin las variables
# indicadoras correspondientes a las asignaturas.

datos_base_bitacora <- datos_modelo_bitacora |>
  dplyr::select(
    -c(
      Carga_academica_efectiva,
      Carga_Declarada_Encuesta,
      Carga_Declarada_Bitacora,
      Dif_Encuesta,
      Horas_Totales,
      Semanas_Registradas,
      Nivel
    )
  ) |>
  dplyr::filter(!is.na(Dif_Bitacora))

datos_base_bitacora <- datos_base_bitacora |>
  dplyr::select(
    -dplyr::starts_with("Factor_Responsabilidad_")
  )

datos_base_bitacora <- datos_base_bitacora |>
  tidyr::drop_na()

datos_completo_bitacora <- datos_base_bitacora

datos_sensibilidad_bitacora <- datos_completo_bitacora |>
  dplyr::select(
    -dplyr::starts_with("Asignatura_")
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.16. Configuración de la validación cruzada de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Generación de particiones agrupadas por estudiante,
# compartidas entre el escenario principal y el
# escenario de sensibilidad.


control_bitacora <- entrenar_modelo(datos_completo_bitacora)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.17. Entrenamiento del escenario principal de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_Dif_Bitacora <- setNames(
  lapply(
    metodos,
    \(x) evaluar_modelo(
      datos_completo_bitacora,
      "Dif_Bitacora",
      x,
      control_bitacora
    )
  ),
  metodos
)

comparacion_corregida_bitacora <-
  comparar_modelos_corregidos(
    resultados = comparacion_Dif_Bitacora,
    datos = datos_completo_bitacora,
    objetivo = "Dif_Bitacora"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.18. Entrenamiento del escenario de sensibilidad de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_Dif_Bitacora_sensibilidad <- setNames(
  lapply(
    metodos,
    \(x) evaluar_modelo(
      datos_sensibilidad_bitacora,
      "Dif_Bitacora",
      x,
      control_bitacora
    )
  ),
  metodos
)

comparacion_corregida_sensibilidad_bitacora <-
  comparar_modelos_corregidos(
    resultados = comparacion_Dif_Bitacora_sensibilidad,
    datos = datos_sensibilidad_bitacora,
    objetivo = "Dif_Bitacora"
  )


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.19. Resultados del desempeño predictivo de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_corregida_bitacora
comparacion_corregida_sensibilidad_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.20. Evaluación de la estabilidad predictiva de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

estabilidad_bitacora <- resumir_diferencias_pareadas(
  resultados = comparacion_Dif_Bitacora,
  datos = datos_completo_bitacora,
  objetivo = "Dif_Bitacora"
)

estabilidad_bitacora$resumen

estabilidad_sensibilidad_bitacora <-
  resumir_diferencias_pareadas(
    resultados = comparacion_Dif_Bitacora_sensibilidad,
    datos = datos_sensibilidad_bitacora,
    objetivo = "Dif_Bitacora"
  )

estabilidad_sensibilidad_bitacora$resumen

comprobar_particiones(estabilidad_bitacora)

comprobar_particiones(
  estabilidad_sensibilidad_bitacora
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.21. Verificación de las particiones de validación cruzada*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Comprobación de que los modelos utilizan las
# particiones definidas para cada comparación.

verificar_indices <- function(resultados, control) {
  
  vapply(
    resultados,
    function(resultado) {
      identical(
        resultado$algoritmo$control$index,
        control$index
      )
    },
    logical(1)
  )
}

verificar_indices(
  comparacion_Dif_Bitacora,
  control_bitacora
)

verificar_indices(
  comparacion_Dif_Bitacora_sensibilidad,
  control_bitacora
)

verificar_indices(
  comparacion_Dif_Encuesta,
  control_encuesta
)

verificar_indices(
  comparacion_Dif_Encuesta_sensibilidad,
  control_encuesta
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.22. Consolidación de los resultados de estabilidad predictiva*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_estabilidad_predictiva <- dplyr::bind_rows(
  
  estabilidad_encuesta$resumen |>
    dplyr::mutate(
      Comparacion = "Encuesta--SCT",
      Escenario = "Principal"
    ),
  
  estabilidad_sensibilidad_encuesta$resumen |>
    dplyr::mutate(
      Comparacion = "Encuesta--SCT",
      Escenario = "Sin percepciones por asignatura"
    ),
  
  estabilidad_bitacora$resumen |>
    dplyr::mutate(
      Comparacion = "Bitácora--SCT",
      Escenario = "Principal"
    ),
  
  estabilidad_sensibilidad_bitacora$resumen |>
    dplyr::mutate(
      Comparacion = "Bitácora--SCT",
      Escenario = "Sin asignatura"
    )
  
) |>
  dplyr::relocate(Comparacion, Escenario)

print(
  tabla_estabilidad_predictiva,
  n = Inf,
  width = Inf
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.23. Presentación de los resultados predictivos definitivos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_corregida_encuesta

comparacion_corregida_sensibilidad_encuesta

comparacion_corregida_bitacora

comparacion_corregida_sensibilidad_bitacora


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.24. Verificación de predictores y número de particiones*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Revisión de las variables utilizadas en cada
# escenario, exclusión del identificador como
# predictor y número efectivo de particiones.

names(datos_completo_encuesta)

names(datos_sensibilidad)

names(datos_completo_bitacora)

names(datos_sensibilidad_bitacora)

"ID" %in% comparacion_Dif_Encuesta[["pls"]]$algoritmo$coefnames

"ID" %in% comparacion_Dif_Bitacora[["earth"]]$algoritmo$coefnames

length(control_encuesta$index)

length(control_bitacora$index)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.25. Función para gráficos de desempeño predictivo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Representación del RMSE medio y su desviación
# estándar entre particiones, junto con el RMSE
# medio del modelo de referencia.


graficar_prediccion <- function(
    tabla_completa,
    tabla_sensibilidad,
    nombre_sensibilidad,
    rmse_referencia_medio
) {
  
  orden_metodos <- tabla_completa |>
    dplyr::arrange(RMSE_Media) |>
    dplyr::pull(Metodo)
  
  datos_grafico <- dplyr::bind_rows(
    
    tabla_completa |>
      dplyr::mutate(Escenario = "Completo"),
    
    tabla_sensibilidad |>
      dplyr::mutate(Escenario = nombre_sensibilidad)
    
  ) |>
    dplyr::mutate(
      
      Metodo = factor(
        Metodo,
        levels = rev(orden_metodos)
      ),
      
      Escenario = factor(
        Escenario,
        levels = c("Completo", nombre_sensibilidad)
      )
      
    )
  
  ggplot(
    datos_grafico,
    aes(
      x = RMSE_Media,
      y = Metodo,
      color = Escenario
    )
  ) +
    
    geom_vline(
      xintercept = rmse_referencia_medio,
      linetype = "dashed",
      color = "black",
      linewidth = 0.7
    ) +
    
    geom_errorbar(
      aes(
        xmin = RMSE_Media - RMSE_SD,
        xmax = RMSE_Media + RMSE_SD
      ),
      orientation = "y",
      width = 0.2,
      position = position_dodge(width = 0.55),
      linewidth = 0.6
    ) +
    
    geom_point(
      position = position_dodge(width = 0.55),
      size = 2.8
    ) +
    
    scale_color_manual(
      values = c("#2878B5", "#D97732")
    ) +
    
    labs(
      x = "RMSE medio (horas semanales)",
      y = "Algoritmo",
      color = NULL,
      caption = paste(
        "Barras: ±1 desviación estándar entre particiones.",
        "Línea discontinua: RMSE medio de referencia.",
        sep = "\n"
      )
    ) +
    
    theme_minimal(base_size = 12) +
    
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.text.y = element_text(color = "black"),
      axis.text.x = element_text(color = "black"),
      plot.caption = element_text(
        hjust = 0,
        size = 9
      )
    )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.26. Cálculo del RMSE medio del modelo de referencia*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

calcular_referencia_media <- function(
    resultado,
    datos,
    objetivo
) {
  
  recuperar_predicciones(
    resultado,
    datos,
    objetivo
  ) |>
    dplyr::group_by(Resample) |>
    dplyr::summarise(
      RMSE_Referencia = sqrt(
        mean((obs - Pred_Referencia)^2)
      ),
      .groups = "drop"
    ) |>
    dplyr::summarise(
      Media = mean(RMSE_Referencia)
    ) |>
    dplyr::pull(Media)
}


referencia_media_encuesta <- calcular_referencia_media(
  comparacion_Dif_Encuesta[["pls"]],
  datos_completo_encuesta,
  "Dif_Encuesta"
)


referencia_media_bitacora <- calcular_referencia_media(
  comparacion_Dif_Bitacora[["earth"]],
  datos_completo_bitacora,
  "Dif_Bitacora"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.27. Gráfico de desempeño predictivo de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

grafico_rmse_encuesta <- graficar_prediccion(
  
  tabla_completa = comparacion_corregida_encuesta,
  
  tabla_sensibilidad =
    comparacion_corregida_sensibilidad_encuesta,
  
  nombre_sensibilidad =
    "Sin percepciones por asignatura",
  
  rmse_referencia_medio =
    referencia_media_encuesta
  
)

grafico_rmse_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.28. Gráfico de desempeño predictivo de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

grafico_rmse_bitacora <- graficar_prediccion(
  
  tabla_completa = comparacion_corregida_bitacora,
  
  tabla_sensibilidad =
    comparacion_corregida_sensibilidad_bitacora,
  
  nombre_sensibilidad =
    "Sin asignatura",
  
  rmse_referencia_medio =
    referencia_media_bitacora
  
)

grafico_rmse_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *10.29. Almacenamiento de las figuras de desempeño predictivo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ggsave(
  filename = "Prediccion_Encuesta.png",
  path = ruta_figuras,
  plot = grafico_rmse_encuesta,
  width = 9,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "Prediccion_Bitacora.png",
  path = ruta_figuras,
  plot = grafico_rmse_bitacora,
  width = 9,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 11. Análisis de la variabilidad de las discrepancias por estudiante ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.1. Construcción de indicadores por estudiante*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Resumen de las discrepancias entre asignaturas
# mediante indicadores de dirección, magnitud,
# dispersión y cobertura de la información.


set.seed(10403)

# Resumen por estudiante
tabla_cluster <- tabla_completa_2 |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    
    # Encuesta
    Dif_Encuesta_Media = media_segura(Dif_Encuesta),
    Dif_Encuesta_Mediana = mediana_segura(Dif_Encuesta),
    Dif_Encuesta_SD = sd_segura(Dif_Encuesta),
    Dif_Encuesta_Min = min_seguro(Dif_Encuesta),
    Dif_Encuesta_Max = max_seguro(Dif_Encuesta),
    Dif_Encuesta_Media_Absoluta = media_segura(abs(Dif_Encuesta)),
    Dif_Encuesta_Max_Absoluta = max_seguro(abs(Dif_Encuesta)),
    Prop_Encuesta_Positiva = media_segura(Dif_Encuesta > 0),
    Prop_Encuesta_Negativa = media_segura(Dif_Encuesta < 0),
    
    # Bitácora
    Dif_Bitacora_Media = media_segura(Dif_Bitacora),
    Dif_Bitacora_Mediana = mediana_segura(Dif_Bitacora),
    Dif_Bitacora_SD = sd_segura(Dif_Bitacora),
    Dif_Bitacora_Min = min_seguro(Dif_Bitacora),
    Dif_Bitacora_Max = max_seguro(Dif_Bitacora),
    Dif_Bitacora_Media_Absoluta = media_segura(abs(Dif_Bitacora)),
    Dif_Bitacora_Max_Absoluta = max_seguro(abs(Dif_Bitacora)),
    Prop_Bitacora_Positiva = media_segura(Dif_Bitacora > 0),
    Prop_Bitacora_Negativa = media_segura(Dif_Bitacora < 0),
    
    # Cobertura
    N_Asignaturas = dplyr::n_distinct(Asignatura),
    N_Encuesta = sum(!is.na(Dif_Encuesta)),
    N_Bitacora = sum(!is.na(Dif_Bitacora)),
    
    # Características de la carga estimada mediante SCT
    
    SCT_Total = round(
      sum(
        Carga_academica_efectiva,
        na.rm = TRUE
      ) * semanas_principal / horas_por_sct,
      8
    ),
    
    SCT_Media = media_segura(
      Carga_academica_efectiva
    ) * semanas_principal / horas_por_sct,
    
    SCT_SD = sd_segura(
      Carga_academica_efectiva
    ) * semanas_principal / horas_por_sct,
    
    SCT_Min = round(
      min_seguro(
        Carga_academica_efectiva
      ) * semanas_principal / horas_por_sct,
      8
    ),
    
    SCT_Max = round(
      max_seguro(
        Carga_academica_efectiva
      ) * semanas_principal / horas_por_sct,
      8
    ),
    
    N_SCT = sum(!is.na(Carga_academica_efectiva)),
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    Cobertura_Encuesta = N_Encuesta / N_Asignaturas,
    Cobertura_Bitacora = N_Bitacora / N_Asignaturas
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.2. Evaluación de la cobertura de las fuentes de información*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de la proporción de asignaturas
# con información de encuesta y bitácora
# para cada estudiante.


cobertura_encuesta <- tabla_cluster |>
  dplyr::summarise(
    Total = dplyr::n(),
    Con_Encuesta = sum(N_Encuesta > 0),
    Cobertura_100 = sum(Cobertura_Encuesta == 1),
    Cobertura_80 = sum(Cobertura_Encuesta >= 0.80),
    Cobertura_60 = sum(Cobertura_Encuesta >= 0.60)
  )

cobertura_bitacora <- tabla_cluster |>
  dplyr::summarise(
    Total = dplyr::n(),
    Con_Bitacora = sum(N_Bitacora > 0),
    Cobertura_100 = sum(Cobertura_Bitacora == 1),
    Cobertura_80 = sum(Cobertura_Bitacora >= 0.80),
    Cobertura_60 = sum(Cobertura_Bitacora >= 0.60)
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.3. Verificación de la información académica por estudiante*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_cluster |>
  dplyr::summarise(
    N_Estudiantes = dplyr::n(),
    ID_Unicos = dplyr::n_distinct(ID),
    Encuesta_Valida = sum(is.finite(Dif_Encuesta_SD)),
    Bitacora_Valida = sum(is.finite(Dif_Bitacora_SD)),
    SCT_Completos = sum(N_SCT == N_Asignaturas),
    SCT_Incompletos = sum(N_SCT != N_Asignaturas),
    Media_Encuesta_No_Nula = sum(
      abs(Dif_Encuesta_Media) > 1e-8,
      na.rm = TRUE
    )
  )

cobertura_encuesta
cobertura_bitacora

# Distribución de la cantidad de asignaturas
tabla_cluster |>
  dplyr::count(N_Asignaturas)

# Distribución de los créditos SCT cursados
tabla_cluster |>
  dplyr::count(SCT_Total)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.4. Selección de estudiantes para el análisis de variabilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Selección de estudiantes con información
# suficiente para calcular la variabilidad
# de las discrepancias entre asignaturas.

# Encuesta: análisis continuo de la variabilidad

variabilidad_encuesta <- tabla_cluster |>
  dplyr::filter(
    Cobertura_Encuesta == 1,
    N_Encuesta >= 2,
    is.finite(Dif_Encuesta_SD)
  )

# Bitácora: dirección y variabilidad

variabilidad_bitacora <- tabla_cluster |>
  dplyr::filter(
    Cobertura_Bitacora >= 0.80,
    N_Bitacora >= 2,
    is.finite(Dif_Bitacora_Media),
    is.finite(Dif_Bitacora_SD)
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.5. Preparación de los datos para evaluar posibles agrupamientos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación exploratoria de la existencia de
# una estructura de agrupamiento en Bitácora--SCT.

cluster_bitacora <- variabilidad_bitacora |>
  dplyr::select(
    ID,
    Dif_Bitacora_Media,
    Dif_Bitacora_SD
  )

datos_cluster_bitacora <- cluster_bitacora |>
  dplyr::select(
    Dif_Bitacora_Media,
    Dif_Bitacora_SD
  ) |>
  scale() |>
  as.data.frame()

# Verificación

nrow(variabilidad_encuesta)
nrow(variabilidad_bitacora)

summary(datos_cluster_bitacora)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.6. Distribución de la variabilidad de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Descripción de la variabilidad de las discrepancias
# y su distribución según la cantidad de asignaturas
# y los créditos SCT cursados.

resumen_variabilidad_encuesta <- variabilidad_encuesta |>
  dplyr::summarise(
    N = dplyr::n(),
    
    Media = mean(Dif_Encuesta_SD),
    SD = sd(Dif_Encuesta_SD),
    Mediana = median(Dif_Encuesta_SD),
    
    Q1 = quantile(Dif_Encuesta_SD, 0.25),
    Q3 = quantile(Dif_Encuesta_SD, 0.75),
    IQR = IQR(Dif_Encuesta_SD),
    
    Min = min(Dif_Encuesta_SD),
    Max = max(Dif_Encuesta_SD)
  )

resumen_variabilidad_encuesta


resumen_variabilidad_asignaturas <-
  variabilidad_encuesta |>
  dplyr::group_by(N_Asignaturas) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media = mean(Dif_Encuesta_SD),
    Mediana = median(Dif_Encuesta_SD),
    SD = sd(Dif_Encuesta_SD),
    Min = min(Dif_Encuesta_SD),
    Max = max(Dif_Encuesta_SD),
    .groups = "drop"
  )

resumen_variabilidad_asignaturas


resumen_variabilidad_sct <- variabilidad_encuesta |>
  dplyr::group_by(SCT_Total) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media = mean(Dif_Encuesta_SD),
    Mediana = median(Dif_Encuesta_SD),
    SD = sd(Dif_Encuesta_SD),
    .groups = "drop"
  )

resumen_variabilidad_sct


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.7. Asociación de la variabilidad con características estructurales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de las asociaciones entre la
# variabilidad de las discrepancias y las
# características de la carga curricular.


variables_estructura <- c(
  "N_Asignaturas",
  "SCT_Total",
  "SCT_Media",
  "SCT_SD"
)

datos_estructura_encuesta <- variabilidad_encuesta |>
  dplyr::filter(
    N_SCT == N_Asignaturas
  )

correlaciones_estructura <- lapply(
  variables_estructura,
  function(variable) {
    
    datos <- datos_estructura_encuesta |>
      dplyr::select(
        Dif_Encuesta_SD,
        dplyr::all_of(variable)
      ) |>
      tidyr::drop_na()
    
    if (
      nrow(datos) < 3 ||
      dplyr::n_distinct(datos[[variable]]) < 2
    ) {
      return(
        data.frame(
          Variable = variable,
          N = nrow(datos),
          Spearman = NA_real_,
          P_value = NA_real_
        )
      )
    }
    
    prueba <- cor.test(
      datos$Dif_Encuesta_SD,
      datos[[variable]],
      method = "spearman",
      exact = FALSE
    )
    
    data.frame(
      Variable = variable,
      N = nrow(datos),
      Spearman = unname(prueba$estimate),
      P_value = prueba$p.value
    )
  }
) |>
  dplyr::bind_rows() |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

correlaciones_estructura

cor_estructura <- datos_estructura_encuesta |>
  dplyr::select(
    dplyr::all_of(variables_estructura)
  ) |>
  cor(
    method = "spearman",
    use = "pairwise.complete.obs"
  )

cor_estructura

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.8. Modelos de variabilidad según características estructurales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Ajuste de modelos de regresión lineal para
# evaluar la relación entre la variabilidad
# de las discrepancias y las características
# estructurales de la carga académica.


modelo_estructura_encuesta <- lm(
  Dif_Encuesta_SD ~
    N_Asignaturas +
    SCT_Media +
    SCT_SD,
  data = datos_estructura_encuesta
)

summary(modelo_estructura_encuesta)

confint(modelo_estructura_encuesta)

car::vif(modelo_estructura_encuesta)


modelo_estructura_encuesta_log <- lm(
  log(Dif_Encuesta_SD) ~
    N_Asignaturas +
    SCT_Media +
    SCT_SD,
  data = datos_estructura_encuesta
)

summary(modelo_estructura_encuesta_log)

confint(modelo_estructura_encuesta_log)

car::vif(modelo_estructura_encuesta_log)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.9. Evaluación de la redundancia entre indicadores de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

redunduancia_bitacora <- cor(
  cluster_bitacora |>
    dplyr::select(-ID),
  use = "pairwise.complete.obs",
  method = "spearman"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.10. Evaluación de posibles agrupamientos mediante la silueta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación exploratoria de la estructura de
# agrupamiento mediante PAM y el coeficiente
# medio de silueta.

evaluar_k <- function(datos, max_k = 6){
  
  set.seed(10403)
  
  resultados <- data.frame(
    K = 2:max_k,
    Silueta = NA_real_
  )
  
  distancia <- dist(datos)
  
  for (k in 2:max_k) {
    
    modelo <- pam(
      datos,
      k = k
    )
    
    sil <- silhouette(
      modelo$clustering,
      distancia
    )
    
    resultados$Silueta[
      resultados$K == k
    ] <- mean(sil[, "sil_width"])
    
  }
  
  resultados
  
}

k_bitacora <- evaluar_k( datos_cluster_bitacora )

k_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.11. Evaluación de posibles agrupamientos mediante el estadístico Gap*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación complementaria de la existencia
# de una estructura de agrupamiento, incluyendo
# la posibilidad de un único grupo.

set.seed(10403)

pam_gap <- function(x, k) {
  
  if (k == 1) {
    return(
      list(
        cluster = rep(1L, nrow(x))
      )
    )
  }
  
  modelo <- cluster::pam(
    x,
    k = k
  )
  
  list(
    cluster = modelo$clustering
  )
}

gap_bitacora <- cluster::clusGap(
  x = as.matrix(datos_cluster_bitacora),
  FUNcluster = pam_gap,
  K.max = 6,
  B = 1000,
  d.power = 2,
  spaceH0 = "scaledPCA",
  verbose = FALSE
)

gap_bitacora

tabla_gap_bitacora <- data.frame(
  K = seq_len(nrow(gap_bitacora$Tab)),
  gap_bitacora$Tab
)

tabla_gap_bitacora

k_gap_bitacora <- cluster::maxSE(
  f = gap_bitacora$Tab[, "gap"],
  SE.f = gap_bitacora$Tab[, "SE.sim"],
  method = "Tibs2001SEmax",
  SE.factor = 1
)

k_gap_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.12. Distribución de los indicadores individuales de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

variables_resumen_bitacora <- c(
  "Dif_Bitacora_Media",
  "Dif_Bitacora_SD",
  "Dif_Bitacora_Media_Absoluta",
  "Dif_Bitacora_Max_Absoluta",
  "Prop_Bitacora_Positiva",
  "Prop_Bitacora_Negativa"
)

resumen_variabilidad_bitacora <- variabilidad_bitacora |>
  dplyr::select(
    dplyr::all_of(variables_resumen_bitacora)
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = "Variable",
    values_to = "Valor"
  ) |>
  dplyr::group_by(Variable) |>
  dplyr::summarise(
    N = sum(is.finite(Valor)),
    Media = mean(Valor, na.rm = TRUE),
    SD = sd(Valor, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Q1 = quantile(Valor, 0.25, na.rm = TRUE),
    Q3 = quantile(Valor, 0.75, na.rm = TRUE),
    IQR = IQR(Valor, na.rm = TRUE),
    Min = min(Valor, na.rm = TRUE),
    Max = max(Valor, na.rm = TRUE),
    .groups = "drop"
  )

print(
  resumen_variabilidad_bitacora,
  width = Inf
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.13. Presentación de los resultados descriptivos y estructurales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Cobertura
cobertura_encuesta
cobertura_bitacora

# Cantidad de estudiantes
nrow(variabilidad_encuesta)
nrow(variabilidad_bitacora)

# Descripción de Encuesta
resumen_variabilidad_encuesta
resumen_variabilidad_asignaturas
resumen_variabilidad_sct

# Relación con características estructurales
correlaciones_estructura
cor_estructura

# Evaluación de Bitácora
k_bitacora
tabla_gap_bitacora
k_gap_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.14. Construcción de las características individuales de los estudiantes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Integración de las características académicas,
# perceptivas y contextuales a nivel de estudiante.

# Datos relacionados a las asignaturas
variables_asignatura <- tabla_completa_2 |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    Nota = mean(Nota, na.rm = TRUE),
    Carga_Percibida = mean(Carga_Percibida_Encuesta, na.rm = TRUE),
    Dificultad = mean(Dificultad_Percibida_Encuesta, na.rm = TRUE),
    Importancia = mean(Importancia_Percibida_Encuesta, na.rm = TRUE),
    Motivacion = mean(Motivacion_Percibida_Encuesta, na.rm = TRUE),
    Dedicacion_Rendimiento = mean(Dedicacion_Rendimiento_Encuesta, na.rm = TRUE),
    .groups = "drop"
  )


# Datos relacionados a los estudiantes
variables_estudiante <- tabla_completa_2 |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    Carrera = dplyr::first(Carrera),
    Nivel = dplyr::first(Nivel),
    Semestre_Abrumador = dplyr::first(Semestre_Abrumador),
    Tiempo_Insuficiente = dplyr::first(Tiempo_Insuficiente),
    Estres_percibido = dplyr::first(Estres_percibido),
    Factor_Salud = dplyr::first(Factor_Salud),
    Responsabilidad_Cuidado = dplyr::first(Responsabilidad_Cuidado),
    Responsabilidad_Financiera = dplyr::first(Responsabilidad_Financiera),
    Factor_Viaje = dplyr::first(Factor_Viaje),
    Factor_Financiamiento = dplyr::first(Factor_Financiamiento),
    Factor_Establecimiento_Escolar = dplyr::first(Factor_Establecimiento_Escolar),
    .groups = "drop"
  )

# Unificación de los datos
caracteristicas_estudiantes <- variables_asignatura |>
  dplyr::left_join(
    variables_estudiante,
    by = "ID"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.15. Integración de los indicadores de variabilidad y características individuales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_variabilidad_encuesta <-
  variabilidad_encuesta |>
  dplyr::left_join(
    caracteristicas_estudiantes,
    by = "ID"
  )

datos_variabilidad_bitacora <-
  variabilidad_bitacora |>
  dplyr::left_join(
    caracteristicas_estudiantes,
    by = "ID"
  )

dim(datos_variabilidad_encuesta)
dim(datos_variabilidad_bitacora)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.16. Función para evaluar asociaciones con características estudiantiles*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Estimación de correlaciones de Spearman e
# intervalos de confianza mediante bootstrap.

correlaciones_variabilidad <- function(datos, objetivo, variables, B = 2000) {
  
  set.seed(10403)
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      datos_aux <- datos |>
        dplyr::select(
          dplyr::all_of(c(objetivo, variable))
        ) |>
        tidyr::drop_na()
      
      x <- datos_aux[[objetivo]]
      y <- datos_aux[[variable]]
      
      if (
        length(x) < 3 ||
        dplyr::n_distinct(x) < 2 ||
        dplyr::n_distinct(y) < 2
      ) {
        return(
          data.frame(
            Variable = variable,
            N = length(x),
            Spearman = NA_real_,
            IC_Inferior = NA_real_,
            IC_Superior = NA_real_,
            P_value = NA_real_
          )
        )
      }
      
      prueba <- cor.test(
        x,
        y,
        method = "spearman",
        exact = FALSE
      )
      
      correlaciones_boot <- replicate(
        B,
        {
          indices <- sample.int(
            length(x),
            replace = TRUE
          )
          
          suppressWarnings(
            cor(
              x[indices],
              y[indices],
              method = "spearman"
            )
          )
        }
      )
      
      IC <- quantile(
        correlaciones_boot,
        probs = c(0.025, 0.975),
        na.rm = TRUE
      )
      
      data.frame(
        Variable = variable,
        N = length(x),
        Spearman = unname(prueba$estimate),
        IC_Inferior = unname(IC[1]),
        IC_Superior = unname(IC[2]),
        P_value = prueba$p.value
      )
    }
  )
  
  dplyr::bind_rows(resultados) |>
    dplyr::mutate(
      P_ajustado = p.adjust(
        P_value,
        method = "BH"
      )
    )
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.17. Selección de características estudiantiles para el análisis de asociaciones*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

variables_comparar <- c(
  "Nota",
  "Carga_Percibida",
  "Dificultad",
  "Importancia",
  "Motivacion",
  "Dedicacion_Rendimiento",
  "Estres_percibido",
  "Tiempo_Insuficiente",
  "Semestre_Abrumador"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.18. Asociaciones entre la variabilidad de Encuesta--SCT y las características estudiantiles*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

asociaciones_variabilidad_encuesta <-
  correlaciones_variabilidad(
    datos = datos_variabilidad_encuesta,
    objetivo = "Dif_Encuesta_SD",
    variables = variables_comparar
  )

asociaciones_variabilidad_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.19. Asociaciones entre los indicadores de Bitácora--SCT y las características estudiantiles*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de las asociaciones con la dirección
# y la variabilidad de las discrepancias.

asociaciones_media_bitacora <-
  correlaciones_variabilidad(
    datos = datos_variabilidad_bitacora,
    objetivo = "Dif_Bitacora_Media",
    variables = variables_comparar
  )

asociaciones_sd_bitacora <-
  correlaciones_variabilidad(
    datos = datos_variabilidad_bitacora,
    objetivo = "Dif_Bitacora_SD",
    variables = variables_comparar
  )

# Ajuste conjunto por comparaciones múltiples

asociaciones_bitacora <- dplyr::bind_rows(
  Media = asociaciones_media_bitacora,
  Variabilidad = asociaciones_sd_bitacora,
  .id = "Medida"
) |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

asociaciones_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.20. Asociaciones perceptivas ajustadas por características estructurales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación exploratoria de las asociaciones
# entre la variabilidad de Encuesta--SCT y las
# percepciones estudiantiles, controlando las
# características estructurales de la carga SCT.

modelo_variabilidad_carga <- lm(
  Dif_Encuesta_SD ~
    N_Asignaturas +
    SCT_Media +
    SCT_SD +
    Carga_Percibida,
  data = datos_variabilidad_encuesta |>
    dplyr::filter(N_SCT == N_Asignaturas)
)

modelo_variabilidad_dificultad <- lm(
  Dif_Encuesta_SD ~
    N_Asignaturas +
    SCT_Media +
    SCT_SD +
    Dificultad,
  data = datos_variabilidad_encuesta |>
    dplyr::filter(N_SCT == N_Asignaturas)
)

summary(modelo_variabilidad_carga)
confint(modelo_variabilidad_carga)

summary(modelo_variabilidad_dificultad)
confint(modelo_variabilidad_dificultad)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.21. Resultados de las asociaciones perceptivas ajustadas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

asociaciones_perceptuales_ajustadas <- data.frame(
  Variable = c(
    "Carga_Percibida",
    "Dificultad"
  ),
  
  Beta = c(
    coef(modelo_variabilidad_carga)[
      "Carga_Percibida"
    ],
    coef(modelo_variabilidad_dificultad)[
      "Dificultad"
    ]
  ),
  
  IC_Inferior = c(
    confint(modelo_variabilidad_carga)[
      "Carga_Percibida", 1
    ],
    confint(modelo_variabilidad_dificultad)[
      "Dificultad", 1
    ]
  ),
  
  IC_Superior = c(
    confint(modelo_variabilidad_carga)[
      "Carga_Percibida", 2
    ],
    confint(modelo_variabilidad_dificultad)[
      "Dificultad", 2
    ]
  ),
  
  P_value = c(
    coef(summary(modelo_variabilidad_carga))[
      "Carga_Percibida", 4
    ],
    coef(summary(modelo_variabilidad_dificultad))[
      "Dificultad", 4
    ]
  ),
  
  N = c(
    nobs(modelo_variabilidad_carga),
    nobs(modelo_variabilidad_dificultad)
  )
) |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

asociaciones_perceptuales_ajustadas

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.22. Diagnóstico de los modelos de variabilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

modelos_variabilidad <- list(
  Estructural = modelo_estructura_encuesta,
  Estructural_Log = modelo_estructura_encuesta_log,
  Carga_Percibida = modelo_variabilidad_carga,
  Dificultad = modelo_variabilidad_dificultad
)

diagnosticos_variabilidad <- lapply(
  names(modelos_variabilidad),
  function(nombre) {
    
    modelo <- modelos_variabilidad[[nombre]]
    
    cook <- cooks.distance(modelo)
    
    residuos <- rstandard(modelo)
    
    prueba_bp <- lmtest::bptest(modelo)
    
    data.frame(
      Modelo = nombre,
      N = nobs(modelo),
      
      Breusch_Pagan_p = prueba_bp$p.value,
      
      Cook_Max = max(cook),
      
      Cook_Sobre_Umbral = sum(
        cook > 4 / nobs(modelo)
      ),
      
      Residuos_Mayores_3 = sum(
        abs(residuos) > 3
      )
    )
  }
) |>
  dplyr::bind_rows()

diagnosticos_variabilidad

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.23. Sensibilidad mediante errores estándar robustos HC3*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de la sensibilidad de las asociaciones
# estimadas frente a la heterocedasticidad mediante
# errores estándar robustos HC3.


resultados_robustos_variabilidad <- lapply(
  names(modelos_variabilidad),
  function(nombre) {
    
    modelo <- modelos_variabilidad[[nombre]]
    
    matriz_robusta <- sandwich::vcovHC(
      modelo,
      type = "HC3"
    )
    
    prueba <- lmtest::coeftest(
      modelo,
      vcov. = matriz_robusta
    )
    
    critico <- qt(
      0.975,
      df = df.residual(modelo)
    )
    
    data.frame(
      Modelo = nombre,
      Variable = rownames(prueba),
      Beta = prueba[, 1],
      SE_Robusto = prueba[, 2],
      
      IC_Inferior =
        prueba[, 1] - critico * prueba[, 2],
      
      IC_Superior =
        prueba[, 1] + critico * prueba[, 2],
      
      P_value = prueba[, 4],
      
      row.names = NULL
    )
  }
) |>
  dplyr::bind_rows()

resultados_robustos_variabilidad

asociaciones_perceptuales_robustas <-
  resultados_robustos_variabilidad |>
  dplyr::filter(
    (Modelo == "Carga_Percibida" &
       Variable == "Carga_Percibida") |
      (Modelo == "Dificultad" &
         Variable == "Dificultad")
  ) |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

asociaciones_perceptuales_robustas

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.24. Sensibilidad de los modelos a observaciones individuales*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Evaluación de la estabilidad de los coeficientes
# mediante la exclusión sucesiva de observaciones.


sensibilidad_individual <- function(modelo, variables) {
  
  # Recuperación de la matriz de diseño
  # y de la variable dependiente del modelo
  X <- model.matrix(modelo)
  y <- model.response(model.frame(modelo))
  
  coeficientes <- lapply(
    seq_len(nrow(X)),
    function(i) {
      
      modelo_aux <- lm.fit(
        x = X[-i, , drop = FALSE],
        y = y[-i]
      )
      
      modelo_aux$coefficients[variables]
    }
  )
  
  coeficientes <- do.call(
    rbind,
    coeficientes
  )
  
  dplyr::bind_rows(
    lapply(
      variables,
      function(variable) {
        
        beta_original <- coef(modelo)[variable]
        
        valores <- coeficientes[, variable]
        valores <- valores[is.finite(valores)]
        
        data.frame(
          Variable = variable,
          
          Beta_Original = unname(beta_original),
          
          Beta_Min = min(valores),
          
          Beta_Max = max(valores),
          
          Cambio_Max = max(
            abs(valores - beta_original)
          ),
          
          Cambios_Signo = sum(
            sign(valores) != sign(beta_original)
          ),
          
          Ajustes_Validos = length(valores),
          
          row.names = NULL
        )
      }
    )
  )
}

sensibilidad_modelos_variabilidad <-
  dplyr::bind_rows(
    
    Estructural = sensibilidad_individual(
      modelo_estructura_encuesta,
      c(
        "N_Asignaturas",
        "SCT_Media",
        "SCT_SD"
      )
    ),
    
    Estructural_Log = sensibilidad_individual(
      modelo_estructura_encuesta_log,
      c(
        "N_Asignaturas",
        "SCT_Media",
        "SCT_SD"
      )
    ),
    
    Carga_Percibida = sensibilidad_individual(
      modelo_variabilidad_carga,
      "Carga_Percibida"
    ),
    
    Dificultad = sensibilidad_individual(
      modelo_variabilidad_dificultad,
      "Dificultad"
    ),
    
    .id = "Modelo"
  )

sensibilidad_modelos_variabilidad

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.25. Gráfico de distribución de la variabilidad de Encuesta--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

graf_dis_encuesta <- ggplot(
  variabilidad_encuesta,
  aes(
    x = Dif_Encuesta_SD,
    y = 0
  )
) +
  geom_boxplot(
    orientation = "y",
    width = 0.15,
    outlier.shape = NA,
    fill = "grey90",
    color = "grey40"
  ) +
  geom_jitter(
    position = position_jitter(
      width = 0,
      height = 0.05,
      seed = 10403
    ),
    size = 2.5,
    alpha = 0.75,
    color = "steelblue"
  ) +
  labs(
    x = paste(
      "Desviación estándar de las discrepancias",
      "(horas/semana)"
    ),
    y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  )

graf_dis_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.26. Gráfico de dirección y variabilidad de Bitácora--SCT*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

graf_dis_bitacora <- ggplot(
  variabilidad_bitacora,
  aes(
    x = Dif_Bitacora_Media,
    y = Dif_Bitacora_SD
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_point(
    size = 3,
    alpha = 0.8,
    color = "steelblue"
  ) +
  labs(
    x = "Discrepancia media (horas/semana)",
    y = paste(
      "Desviación estándar de las discrepancias",
      "(horas/semana)"
    )
  ) +
  theme_minimal()

graf_dis_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.27. Representación gráfica del estadístico Gap*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

graf_gap_bitacora <- ggplot(
  tabla_gap_bitacora,
  aes(x = K, y = gap)
) +
  geom_errorbar(
    aes(
      ymin = gap - SE.sim,
      ymax = gap + SE.sim
    ),
    width = 0.12
  ) +
  geom_line(
    color = "steelblue"
  ) +
  geom_point(
    size = 3,
    color = "steelblue"
  ) +
  geom_point(
    data = tabla_gap_bitacora |>
      dplyr::filter(K == k_gap_bitacora),
    color = "firebrick",
    size = 3.5
  ) +
  scale_x_continuous(
    breaks = 1:6
  ) +
  labs(
    x = "Número de grupos (K)",
    y = "Estadístico Gap"
  ) +
  theme_minimal()

graf_gap_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *11.28. Exportación de los gráficos de variabilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ggsave(
  filename = "Variabilidad_Encuesta.png",
  plot = graf_dis_encuesta,
  path = ruta_figuras,
  width = 8,
  height = 3.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "Variabilidad_Bitacora.png",
  plot = graf_dis_bitacora,
  path = ruta_figuras,
  width = 8,
  height = 5,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "Gap_Bitacora.png",
  plot = graf_gap_bitacora,
  path = ruta_figuras,
  width = 7,
  height = 5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 12. Análisis descriptivo de las discrepancias por asignatura ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *12.1. Estadísticos descriptivos por asignatura*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Resumen de las discrepancias Encuesta--SCT y
# Bitácora--SCT según asignatura, incluyendo
# cantidad de estudiantes, media, desviación
# estándar y valores extremos.

resumen_asignatura_encuesta <- tabla_completa_2 |>
  dplyr::filter(
    !is.na(Asignatura),
    !is.na(Dif_Encuesta)
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    Media = mean(Dif_Encuesta),
    SD = sd(Dif_Encuesta),
    Min = min(Dif_Encuesta),
    Max = max(Dif_Encuesta),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(N))


resumen_asignatura_bitacora <- tabla_completa_2 |>
  dplyr::filter(
    !is.na(Asignatura),
    !is.na(Dif_Bitacora)
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    Media = mean(Dif_Bitacora),
    SD = sd(Dif_Bitacora),
    Min = min(Dif_Bitacora),
    Max = max(Dif_Bitacora),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(N))

# Codigo ---- 


#' #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' #' *Comprobación de las semanas*
#' #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' 
#' Semana_Prueba_Spear <- cor.test(
#'   datos_modelo_bitacora$Semanas_Registradas,
#'   datos_modelo_bitacora$Dif_Bitacora,
#'   method = "spearman",
#'   exact = FALSE
#' )
#' 
#' Semana_Resumen_MMS<-datos_modelo_bitacora |>
#'   group_by(Semanas_Registradas) |>
#'   summarise(
#'     N = n(),
#'     Media_Dif = mean(Dif_Bitacora, na.rm = TRUE),
#'     Mediana_Dif = median(Dif_Bitacora, na.rm = TRUE),
#'     SD_Dif = sd(Dif_Bitacora, na.rm = TRUE),
#'     .groups = "drop"
#'   )
#' 
#' ggsave(
#'   "Variabilidad_Encuesta.png",
#'   path = ruta_figuras,
#'   plot = graf_dis_encuesta,
#'   width = 8,
#'   height = 3.5,
#'   dpi = 300
#' )
#' 
#' ggsave(
#'   "Variabilidad_Bitacora.png",
#'   path = ruta_figuras,
#'   plot = graf_dis_bitacora,
#'   width = 8,
#'   height = 5,
#'   dpi = 300
#' )
#' 
#' ggsave(
#'   "Gap_Bitacora.png",
#'   path = ruta_figuras,
#'   plot = graf_gap_bitacora,
#'   width = 7,
#'   height = 5,
#'   dpi = 300
#' )
