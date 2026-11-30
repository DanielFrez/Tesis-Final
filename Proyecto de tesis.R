# Instalar los paquetes ====

paquete<-c(
  "pkgbuild",
  "klaR",
  "remotes",
  "dplyr",
  "cluster",
  "factoextra",
  "readxl",
  "tidyr",
  "fastDummies",
  "stringi",
  "stringr",
  "vegan",
  "splitstackshape",
  "FactoMineR",
  "ggplot2",
  "randomcoloR",
  "stringdist",
  "writexl",
  "corrplot",
  "caret",
  "earth",
  "Formula",
  "plotmo",
  "plotrix",
  "ranger",
  "shapviz",
  "DALEX",
  "xgboost",
  "ingredients",
  "DALEXtra",
  "elasticnet",
  "DescTools",
  "lme4",
  "lmerTest",
  "DescTools",
  "effectsize",
  "boot",
  "kernelshap",
  "fpc")

for (pkn in paquete) {
  if(!requireNamespace(pkn, quietly = TRUE )){
    print(pkn)
    install.packages(pkn)
  }
  library(pkn, character.only = TRUE)
}

# Obtención de los datos ####

# Se setea la dirección donde se trabajaran los datos, no los datos de por si
setwd("C:/Users/danit/Desktop/Datos Para Tesis") #esto indica donde sera el directorio que se trabajara (es más facil recojer los datos)

#Se guarda la dirección de los datos a utilizar, en caso de necesitarlo, se puede agregar más datos
ruta_encuesta <- ("Dato Relevante 1. Respuestas Encuesta DeterminaUSACH (anonimizado).xlsx")
ruta_bitacora <- ("Dato Relevante 2. DatosCategorizadosBitácoras.xlsx")
ruta_notas <- ("Dato Relevante 3. Cursos - Notas - 2_2023.xlsx")
ruta_sct <- ("Dato Relevante 4. Sct - Asignaturas.xlsx")


#Se guarda los datos a utilizar en data.frames con sus nombres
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

set.seed(10403)

# Funciones para estandarizar ----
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

bland_altman_repetido <- function(datos){
  
  modelo <- lmer(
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

# Estandarización de la notas ====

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


# Estandarización de la SCT ====

# Normlaizar los nombres de los datos dentro del documento de sct
for (col in names(sct)) {
  sct[[col]] <- normalizar_romanos(sct[[col]])
  sct[[col]] <- limpiar_texto_bitacora(sct[[col]])
}
# Transformar los datos obtenidos a datos numericos
sct$Carga_academica_efectiva <- as.integer(sct$Carga_academica_efectiva)

# Estandarizar los datos obtenidos a Horas/semana
sct_HoraSemnas <- sct |>
  mutate(Carga_academica_efectiva = Carga_academica_efectiva * 30 / 18)


# Estandarización de las Encuesta ####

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

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Eliminación de carreras de postgrado*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

carreras_eliminar <- c(
  "magister en ingenieria informatica",
  "doctorado",
  "doctorado en ciencias de la ingenieria con mencion en informatica"
)

encuesta <- encuesta |>
  filter(!Carrera %in% carreras_eliminar)

# Copia de seguridad antigua
encuesta_procesada <- encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Diccionario*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

diccionario <- list()

for (carrera in unique(encuesta$Carrera)) {
  
  columnas_asignaturas <- paste0("Asignatura ", 1:6)
  
  asignaturas_carrera <- encuesta |>
    filter(Carrera == carrera) |>
    select(all_of(columnas_asignaturas)) |>
    unlist(use.names = FALSE) |>
    unique() |>
    na.omit()
  
  asignatura_sct <- sct |>
    filter(Carrera == carrera) |>
    pull(Asignatura)
  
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

diccionario <- bind_rows(diccionario)

casos_raros <- diccionario |>
  filter(Distancia > 0.30)

diccionario <- diccionario |>
  filter(Distancia <= 0.30)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revición antes del diccionario*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Aplicación del nuevo diccionario*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Registros que serán eliminados
encuesta %>%
  filter(Carrera %in% carreras_eliminar) %>%
  count(Carrera)

# Cantidad total
encuesta %>%
  filter(Carrera %in% carreras_eliminar) %>%
  summarise(N = n())

# Identificar los registros sin mostrar información personal
encuesta %>%
  filter(Carrera %in% carreras_eliminar) %>%
  select(ID, Carrera)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
encuesta <- encuesta |>
  dplyr::filter(!Carrera %in% carreras_eliminar)

nrow(encuesta)

encuesta %>%
  count(Carrera, sort = TRUE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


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
  horas_semana <- total_sct * 30 / 18
  
  for(j in 1:6){
    paste0("Fila = ", i,"/", "asignatura = ", j)
    encuesta[[paste0("Carga_Declarada_Encuesta ", j)]][i] <- encuesta[[paste0("Carga_Declarada_Encuesta ", j)]][i] * horas_semana
  }
}

# Comprobar Encuesta ====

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
      Horas_SCT_Semana = sum(sct_asignaturas, na.rm = TRUE) * 30 / 18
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

# Estandarización de la bitácora ----

# Eliminación de la columna ...9
for (i in 2:length(bitacora)) {
  if("...9" %in% names(bitacora[[i]])){
    bitacora[[i]]$...9 <- NULL
  }
}

# Estandarización de la escritura
for (i in 2:length(bitacora)) {
  columnas <- colnames(bitacora[[i]][-(1)])
  bitacora[[i]][columnas] <- lapply(
    bitacora[[i]][columnas],
    limpiar_texto_bitacora
  )
}

# Calcula la cantidad maxima de columnas que se haran
max_columna <- 0
for(i in 2:length(bitacora)){
  n <- max(lengths(strsplit(bitacora[[i]]$subcategoría, ";", fixed = TRUE)), na.rm = TRUE)
  if(n > max_columna){
    max_columna <- n
  }
}

# Separación de los datos compuestos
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


# Tabla Descriptivas ====


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Tabla descriptiva basada en la notas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Tabla descriptiva basada en la encuesta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Tabla de factores externos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Revisión Encuesta - Notas*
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
#' *Creación de las tablas*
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
#' *IDs de los estudiantes con problemas*
#' *Laboratorio de biomecanica*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Debido a análisis del diccionario se a decidió manualmente corregir esas asignaturas
# Se encuentran dos grupos, el primero son estudiantes que contienen laboratorio de biomecanica
# pero se le asigna biomecanica. Y el otro se le asigna la asignatura a biomecanica cuando no la tiene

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
#' *Formación de la tabla bitacora*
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
#' *Revisión de los casos raros*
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
#' *Revisión manual de los casos raros*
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
#' *Revisión manual de los casos raros*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

casos_academicos_rechazados <- casos_raros_bitacora_completo |>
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

casos_academicos_rechazados

# Revisar los casos en Notas

ids_rechazados <- casos_academicos_rechazados$ID

notas |>
  dplyr::filter(CÓDIGO %in% ids_rechazados) |>
  dplyr::select(CÓDIGO, starts_with("CURSO")) |>
  dplyr::arrange(CÓDIGO)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Creación de la tabla descriptiva*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Revisión de los datos*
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


# Coeficientes ----

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Nombres de las variables*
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
#' *Correlaciones con bootstrap por estudiante*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Resultados Conjuntos*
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
#' *Grafico de Correlación*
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
#' *ForestPlot de la correlaciones*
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
  modelo_correlacion,
  width = 10,
  height = 6,
  dpi = 300
)


# Entrega

save(
  matriz_spearman,
  matriz_pearson,
  matriz_kendall,
  resultados_correlacion_final,
  grafico_correlaciones,
  file = "Datos_transferibles.RData"
)

# Selección exploratorio ####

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

# Transformar los datos likert a numerico
c_likert <- c( "Semestre_Abrumador", "Tiempo_Insuficiente", "Estres_percibido", "Dificultad_Percibida_Encuesta", "Importancia_Percibida_Encuesta", "Motivacion_Percibida_Encuesta", "Dedicacion_Rendimiento_Encuesta")
for (n in c_likert) {tabla_completa[[n]] <- as.numeric(likert(tabla_completa[[n]]))}

# Transformar respuestas si/no a binario
tabla_completa <- tabla_completa %>%
  mutate(Factor_Salud = ifelse(Factor_Salud =="si", 1, 0))

# Remplaza las carreras del doctorados a otras carreras
tabla_completa[["Carrera"]] <- Carreras(tabla_completa[["Carrera"]])
# Transformar en dummy algunas columnas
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

# Abrevia los nombres que son demasiados largos
names(tabla_completa) <- avreviacion(names(tabla_completa))
# remplaza los espacios con "_"
names(tabla_completa) <- gsub("\\s+", "_", names(tabla_completa))

# Abrevia los nombres que son demasiados largos
names(tabla_completa_2) <- avreviacion(names(tabla_completa_2))
lista <- c("Factor_Responsabilidad", "Factor_Viaje", "Factor_Financiamiento", "Factor_Establecimiento_Escolar", "Asignatura", "Carrera")
for (col in lista) {tabla_completa_2[col] <- lapply(tabla_completa_2[col], avreviacion)}
names(tabla_completa_2) <- gsub("\\s+", "_", names(tabla_completa_2))

# Discrepancias respecto de la carga nominal SCT ----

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
#' *Histogramas de los datos*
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

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Entrega de Bland-Altman*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resultado_ba_encuesta_final
resultado_ba_bitacora


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Tabla Bland-Altman*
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
#' *Modelo Bland-Altman*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Modelos de Bland-Altman*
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



save(
  #Discrepandia
  tabla_comparativa,
  histograma_Dif_Encuesta,
  histograma_Dif_Bitacora,
  # Bland-Altman
  tabla_bland_altman,
  Bland_Altman_Dif_Encuesta,
  Bland_Altman_Dif_Bitacora,
  file = "Datos_Bland_altman.RData"
)
# Sesgo Semanas 18, 20, 22 ----

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Prueba de sensibilidad de semanas 18, 20, 22*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


tabla_sensibilidad <- tabla_descriptiva |>
  dplyr::mutate(
    
    # SCT
    SCT_18 = Carga_academica_efectiva,
    SCT_20 = Carga_academica_efectiva * 18 / 20,
    SCT_22 = Carga_academica_efectiva * 18 / 22,
    
    # Encuesta
    Encuesta_18 = Carga_Declarada_Encuesta,
    Encuesta_20 = Carga_Declarada_Encuesta * 18 / 20,
    Encuesta_22 = Carga_Declarada_Encuesta * 18 / 22,
    
    # Bitácora
    Bitacora_18 = Carga_Declarada_Bitacora,
    Bitacora_20 = Carga_Declarada_Bitacora,
    Bitacora_22 = Carga_Declarada_Bitacora
  )

tabla_sensibilidad <- tabla_sensibilidad |>
  dplyr::mutate(
    
    # Encuesta - SCT
    Dif_Encuesta_18 = Encuesta_18 - SCT_18,
    Dif_Encuesta_20 = Encuesta_20 - SCT_20,
    Dif_Encuesta_22 = Encuesta_22 - SCT_22,
    
    # Bitácora - SCT
    Dif_Bitacora_18 = Bitacora_18 - SCT_18,
    Dif_Bitacora_20 = Bitacora_20 - SCT_20,
    Dif_Bitacora_22 = Bitacora_22 - SCT_22
  )

resumen_sensibilidad <- dplyr::bind_rows(
  
  # ENCUESTA
  tabla_sensibilidad |>
    tidyr::drop_na(Encuesta_18, SCT_18) |>
    dplyr::summarise(
      Comparacion = "Encuesta - SCT",
      Semanas = 18,
      N = dplyr::n(),
      Media_SCT = mean(SCT_18),
      Media_Declarada = mean(Encuesta_18),
      Media_Diferencia = mean(Dif_Encuesta_18),
      SD_Diferencia = sd(Dif_Encuesta_18),
      Mediana_Diferencia = median(Dif_Encuesta_18),
      Q1_Diferencia = quantile(Dif_Encuesta_18, 0.25),
      Q3_Diferencia = quantile(Dif_Encuesta_18, 0.75),
      Prop_Negativa = mean(Dif_Encuesta_18 < 0),
      Prop_Positiva = mean(Dif_Encuesta_18 > 0)
    ),
  
  tabla_sensibilidad |>
    tidyr::drop_na(Encuesta_20, SCT_20) |>
    dplyr::summarise(
      Comparacion = "Encuesta - SCT",
      Semanas = 20,
      N = dplyr::n(),
      Media_SCT = mean(SCT_20),
      Media_Declarada = mean(Encuesta_20),
      Media_Diferencia = mean(Dif_Encuesta_20),
      SD_Diferencia = sd(Dif_Encuesta_20),
      Mediana_Diferencia = median(Dif_Encuesta_20),
      Q1_Diferencia = quantile(Dif_Encuesta_20, 0.25),
      Q3_Diferencia = quantile(Dif_Encuesta_20, 0.75),
      Prop_Negativa = mean(Dif_Encuesta_20 < 0),
      Prop_Positiva = mean(Dif_Encuesta_20 > 0)
    ),
  
  tabla_sensibilidad |>
    tidyr::drop_na(Encuesta_22, SCT_22) |>
    dplyr::summarise(
      Comparacion = "Encuesta - SCT",
      Semanas = 22,
      N = dplyr::n(),
      Media_SCT = mean(SCT_22),
      Media_Declarada = mean(Encuesta_22),
      Media_Diferencia = mean(Dif_Encuesta_22),
      SD_Diferencia = sd(Dif_Encuesta_22),
      Mediana_Diferencia = median(Dif_Encuesta_22),
      Q1_Diferencia = quantile(Dif_Encuesta_22, 0.25),
      Q3_Diferencia = quantile(Dif_Encuesta_22, 0.75),
      Prop_Negativa = mean(Dif_Encuesta_22 < 0),
      Prop_Positiva = mean(Dif_Encuesta_22 > 0)
    ),
  
  # BITÁCORA
  tabla_sensibilidad |>
    tidyr::drop_na(Bitacora_18, SCT_18) |>
    dplyr::summarise(
      Comparacion = "Bitácora - SCT",
      Semanas = 18,
      N = dplyr::n(),
      Media_SCT = mean(SCT_18),
      Media_Declarada = mean(Bitacora_18),
      Media_Diferencia = mean(Dif_Bitacora_18),
      SD_Diferencia = sd(Dif_Bitacora_18),
      Mediana_Diferencia = median(Dif_Bitacora_18),
      Q1_Diferencia = quantile(Dif_Bitacora_18, 0.25),
      Q3_Diferencia = quantile(Dif_Bitacora_18, 0.75),
      Prop_Negativa = mean(Dif_Bitacora_18 < 0),
      Prop_Positiva = mean(Dif_Bitacora_18 > 0)
    ),
  
  tabla_sensibilidad |>
    tidyr::drop_na(Bitacora_20, SCT_20) |>
    dplyr::summarise(
      Comparacion = "Bitácora - SCT",
      Semanas = 20,
      N = dplyr::n(),
      Media_SCT = mean(SCT_20),
      Media_Declarada = mean(Bitacora_20),
      Media_Diferencia = mean(Dif_Bitacora_20),
      SD_Diferencia = sd(Dif_Bitacora_20),
      Mediana_Diferencia = median(Dif_Bitacora_20),
      Q1_Diferencia = quantile(Dif_Bitacora_20, 0.25),
      Q3_Diferencia = quantile(Dif_Bitacora_20, 0.75),
      Prop_Negativa = mean(Dif_Bitacora_20 < 0),
      Prop_Positiva = mean(Dif_Bitacora_20 > 0)
    ),
  
  tabla_sensibilidad |>
    tidyr::drop_na(Bitacora_22, SCT_22) |>
    dplyr::summarise(
      Comparacion = "Bitácora - SCT",
      Semanas = 22,
      N = dplyr::n(),
      Media_SCT = mean(SCT_22),
      Media_Declarada = mean(Bitacora_22),
      Media_Diferencia = mean(Dif_Bitacora_22),
      SD_Diferencia = sd(Dif_Bitacora_22),
      Mediana_Diferencia = median(Dif_Bitacora_22),
      Q1_Diferencia = quantile(Dif_Bitacora_22, 0.25),
      Q3_Diferencia = quantile(Dif_Bitacora_22, 0.75),
      Prop_Negativa = mean(Dif_Bitacora_22 < 0),
      Prop_Positiva = mean(Dif_Bitacora_22 > 0)
    )
)

resumen_sensibilidad


# Entrega Discrepancias respecto de la carga nominal SCT ----

# datos_encuesta
# datos_bitacora
# tabla_comparativa
# histograma_Dif_Encuesta
# histograma_Dif_Bitacora
# modelo_proporcional_encuesta
# modelo_proporcional_bitacora
# coef_encuesta
# coef_bitacora
# resultado_ba_encuesta
# resultado_ba_bitacora
# tabla_bland_altman_final
# Bland_Altman_Dif_Encuesta
# Bland_Altman_Dif_Bitacora

# Modelo Mixto - Generación de los datos ----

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

variables_modelo <- c(
  "Nota",
  "Carrera",
  "Nivel",
  "Carga_Percibida_Encuesta",
  "Semestre_Abrumador",
  "Tiempo_Insuficiente",
  "Estres_percibido",
  "Dificultad_Percibida_Encuesta",
  "Importancia_Percibida_Encuesta",
  "Motivacion_Percibida_Encuesta",
  "Dedicacion_Rendimiento_Encuesta",
  "Factor_Salud",
  "Responsabilidad_Cuidado",
  "Responsabilidad_Financiera",
  "Factor_Viaje",
  "Factor_Financiamiento",
  "Factor_Establecimiento_Escolar"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Caso ID*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_modelo_encuesta_ID <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Dif_Encuesta,
    Asignatura,
    all_of(variables_modelo)
  ) |>
  tidyr::drop_na()

nrow(datos_modelo_encuesta_ID)

datos_modelo_bitacora_ID <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Dif_Bitacora,
    Asignatura,
    all_of(variables_modelo)
  ) |>
  tidyr::drop_na()

nrow(datos_modelo_bitacora_ID)


# Modelo Mixto - Diferencia Encuesta ----



datos_modelo_encuesta <- tabla_completa_2 |>
  dplyr::select(
    Dif_Encuesta,
    Asignatura,
    all_of(variables_modelo)
  ) |>
  tidyr::drop_na()


MME_Perceptual_diagnostico_ID <- lmer(
  Dif_Encuesta ~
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
  data = datos_modelo_encuesta_ID,
  REML = FALSE
)

MME_Perceptual <- lmer(
  Dif_Encuesta ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1 | Asignatura),
  data = datos_modelo_encuesta,
  REML = FALSE
)

MME_Academico <- lmer(
  Dif_Encuesta ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Nota +
    Carrera +
    (1 | Asignatura),
  data = datos_modelo_encuesta,
  REML = FALSE
)

MME_Completo <- lmer(
  Dif_Encuesta ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Nota +
    Carrera +
    Factor_Salud +
    Responsabilidad_Cuidado +
    Responsabilidad_Financiera +
    Factor_Viaje +
    Factor_Financiamiento +
    Factor_Establecimiento_Escolar +
    (1 | Asignatura),
  data = datos_modelo_encuesta,
  REML = FALSE
)

# Modelo Mixto - Diferencia Bitácora ----

datos_modelo_bitacora <- tabla_completa_2 |>
  dplyr::select(
    Dif_Bitacora,
    Asignatura,
    all_of(variables_modelo)
  ) |>
  tidyr::drop_na()

datos_modelo_bitacora_civil_ejecu <- datos_modelo_bitacora_ID |>
  mutate(
    Carrera_Agrupada = case_when(
      Carrera %in% c(
        "ing cv en inf",
        "ing cv en biomedica"
      ) ~ "Civil",
      
      Carrera %in% c(
        "ing de ejec en inf",
        "ing ejec en minas"
      ) ~ "Ejecucion",
      
      TRUE ~ NA_character_
    ),
    Carrera_Agrupada = factor(Carrera_Agrupada)
  )

MMB_Perceptual_Sin_ID <- lmer(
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
  data = datos_modelo_bitacora,
  REML = FALSE
)

MMB_Perceptual <- lmer(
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

MMB_Academico <- lmer(
  Dif_Bitacora ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Nota +
    Carrera +
    (1 | ID) +
    (1 | Asignatura),
  data = datos_modelo_bitacora_ID,
  REML = FALSE
)

MMB_Completo <- lmer(
  Dif_Bitacora ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Nota +
    Carrera +
    Factor_Salud +
    Responsabilidad_Cuidado +
    Responsabilidad_Financiera +
    Factor_Viaje +
    Factor_Financiamiento +
    Factor_Establecimiento_Escolar +
    (1 | ID) +
    (1 | Asignatura),
  data = datos_modelo_bitacora_ID,
  REML = FALSE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *sensibilidad ejecu_civil*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

MMB_Perceptual_ejecu_civil <- lmer(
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
  data = datos_modelo_bitacora_civil_ejecu,
  REML = FALSE
)

MMB_Academico_ejecu_civil <- lmer(
  Dif_Bitacora ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Nota +
    Carrera_Agrupada +
    (1 | ID) +
    (1 | Asignatura),
  data = datos_modelo_bitacora_civil_ejecu,
  REML = FALSE
)

MMB_Completo_ejecu_civil <- lmer(
  Dif_Bitacora ~
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Nota +
    Carrera_Agrupada +
    Factor_Salud +
    Responsabilidad_Cuidado +
    Responsabilidad_Financiera +
    Factor_Viaje +
    Factor_Financiamiento +
    Factor_Establecimiento_Escolar +
    (1 | ID) +
    (1 | Asignatura),
  data = datos_modelo_bitacora_civil_ejecu,
  REML = FALSE
)

summary(MMB_Perceptual_ejecu_civil)
summary(MMB_Academico_ejecu_civil)
summary(MMB_Completo_ejecu_civil)

anova(
  MMB_Perceptual_ejecu_civil,
  MMB_Academico_ejecu_civil,
  MMB_Completo_ejecu_civil
)

AIC(
  MMB_Perceptual_ejecu_civil,
  MMB_Academico_ejecu_civil,
  MMB_Completo_ejecu_civil
)

BIC(
  MMB_Perceptual_ejecu_civil,
  MMB_Academico_ejecu_civil,
  MMB_Completo_ejecu_civil
)

# Modelo Mixto - Entrega de datos ----

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión Modelo Mixto Encuesta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

summary(MME_Perceptual_diagnostico_ID); summary(MME_Perceptual)
isSingular(MME_Perceptual_diagnostico_ID, tol = 1e-4); isSingular(MME_Perceptual, tol = 1e-4)
VarCorr(MME_Perceptual_diagnostico_ID); VarCorr(MME_Perceptual)

confint(
  MME_Perceptual,
  parm = "beta_",
  method = "Wald"
)

summary(MME_Academico)
isSingular(MME_Academico, tol = 1e-4)
fixef(MME_Academico, add.dropped = TRUE)
attr(getME(MME_Academico, "X"), "col.dropped")
VarCorr(MME_Academico)

summary(MME_Completo)
isSingular(MME_Completo, tol = 1e-4)
fixef(MME_Completo, add.dropped = TRUE)
attr(getME(MME_Completo, "X"), "col.dropped")
VarCorr(MME_Completo)

comparacion_MME <- anova(
  MME_Perceptual,
  MME_Academico,
  MME_Completo
)

comparacion_MME

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión Modelo Mixto Bitácora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

summary(MMB_Perceptual_Sin_ID); summary(MMB_Perceptual)
isSingular(MMB_Perceptual_Sin_ID, tol = 1e-4); isSingular(MMB_Perceptual, tol = 1e-4)
VarCorr(MMB_Perceptual_Sin_ID); VarCorr(MMB_Perceptual)

confint(
  MMB_Perceptual,
  parm = "beta_",
  method = "Wald"
)

summary(MMB_Academico)
isSingular(MMB_Academico, tol = 1e-4)
fixef(MMB_Academico, add.dropped = TRUE)
attr(getME(MMB_Academico, "X"), "col.dropped")
VarCorr(MMB_Academico)

summary(MMB_Completo)
isSingular(MMB_Completo, tol = 1e-4)
fixef(MMB_Completo, add.dropped = TRUE)
attr(getME(MMB_Completo, "X"), "col.dropped")
VarCorr(MMB_Completo)

comparacion_MMB <- anova(
  MMB_Perceptual,
  MMB_Academico,
  MMB_Completo
)

comparacion_MMB

# Datos Extras
#  Se eliminaron las columnas "Nivel8" y "Factor_Responsabilidadsi_financiaro_cuidado"
#  Porque lmer puede estimar coeficiente de independencia.

summary(MME_Academico)
isSingular(MME_Academico, tol = 1e-4)
VarCorr(MME_Academico)
fixef(MME_Completo, add.dropped = TRUE)
fixef(MME_Academico, add.dropped = TRUE)
attr(getME(MME_Completo, "X"), "col.dropped")
attr(getME(MME_Academico, "X"), "col.dropped")
nobs(MME_Perceptual)
nobs(MME_Academico)
nobs(MME_Completo)
isSingular(MME_Perceptual)
isSingular(MME_Academico)
isSingular(MME_Completo)
comparacion_MME <- anova(
  MME_Perceptual,
  MME_Academico,
  MME_Completo
)
comparacion_MME

# Sesgo ----

# tabla_descriptiva$RespondioBitacora <-
#   !is.na(tabla_descriptiva$Carga_Declarada_Bitacora)

# Generación de tabla para ver el sesgo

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
#' *Pruebas de posible sesgo de selección*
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
#' *Prueba exacta de Fisher*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Prueba de Wilcoxon*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Unión de resultados y ajuste BH*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
#' *Resultados*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

resultados_sesgo
nombres_sesgo <- names(sesgo_estudiantes)



save(
  nombres_sesgo,
  resultados_sesgo,
  file = "Sesgo_Encontrado.RData"
)

# Validación Cruzada Datos Previos ====

#' *-----------ENTRENAMIENTO DE LOS MODELOS-----------*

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

# Función para el entrenamiento de los datos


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


#' *-----------MODELAMIENTOS DE LAS CARGAS-----------*

# El algoritmo XGBoost no pudo ser evaluado debido a una incompatibilidad entre la versión del paquete xgboost y la implementación del método xgbTree del paquete caret, produciendo el error ALTLIST classes must provide a Set_elt method. No corresponde a un problema de los datos utilizados, sino a una incompatibilidad entre dependencias del entorno de ejecución.

#' *modelamiento diferencias*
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

# validación Cruzada verificación Encuesta ----


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Comprobación sensibilidad* 
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_modelo_encuesta <- dummy_columns(
  tabla_completa_2,
  select_columns = c_dummys,
  remove_selected_columns = TRUE,
  remove_first_dummy = TRUE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Selección de los datos para los modelos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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

# Generación de control para la encuesta
control_encuesta <- entrenar_modelo(datos_completo_encuesta)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión encuesta completo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

baseline_Dif_Encuesta <- calcular_baseline(
  datos = datos_completo_encuesta,
  objetivo = "Dif_Encuesta",
  control = control_encuesta
)

rmse_baseline_encuesta <- mean(
  baseline_Dif_Encuesta$RMSE,
  na.rm = TRUE
)

comparacion_completa_encuesta <- dplyr::bind_rows(
  lapply(
    comparacion_Dif_Encuesta,
    function(x) x$metricas
  )
)

rownames(comparacion_completa_encuesta) <- NULL

comparacion_completa_encuesta <- comparacion_completa_encuesta |>
  dplyr::mutate(
    Mejora_RMSE = 100 * (
      rmse_baseline_encuesta - RMSE
    ) / rmse_baseline_encuesta
  ) |>
  dplyr::arrange(RMSE)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Grafico RMSE*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

grafico_rmse_encuesta <- comparacion_completa_encuesta |>
  mutate(
    Metodo = reorder(Metodo, RMSE)
  ) |>
  ggplot(aes(x = Metodo, y = RMSE)) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(
      ymin = RMSE - RMSE_SD,
      ymax = RMSE + RMSE_SD
    ),
    width = 0.2
  ) +
  coord_flip() +
  labs(
    x = "Modelo",
    y = "RMSE",
    title = "RMSE de los modelos predictivos para Encuesta--SCT"
  ) +
  theme_minimal(base_size = 12)

grafico_rmse_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión encuesta sensibilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

comparacion_sensibilidad_encuesta <- dplyr::bind_rows(
  lapply(
    comparacion_Dif_Encuesta_sensibilidad,
    function(x) x$metricas
  )
)

rownames(comparacion_sensibilidad_encuesta) <- NULL

comparacion_sensibilidad_encuesta <- comparacion_sensibilidad_encuesta |>
  dplyr::mutate(
    Mejora_RMSE = 100 * (
      rmse_baseline_encuesta - RMSE
    ) / rmse_baseline_encuesta
  ) |>
  dplyr::arrange(RMSE)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Entrega comparación encuesta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_completa_encuesta
comparacion_sensibilidad_encuesta



# validación Cruzada verificación Bitácora ----


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Comprobación sensibilidad* 
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_modelo_bitacora <- dummy_columns(
  tabla_completa_2,
  select_columns = c_dummys,
  remove_selected_columns = TRUE,
  remove_first_dummy = TRUE
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Selección de los datos para los modelos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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

# Generación de control para la bitacora
control_bitacora <- entrenar_modelo(datos_completo_bitacora)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión bitacora completo*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

baseline_Dif_Bitacora <- calcular_baseline(
  datos = datos_completo_bitacora,
  objetivo = "Dif_Bitacora",
  control = control_bitacora
)

rmse_baseline_bitacora <- mean(
  baseline_Dif_Bitacora$RMSE,
  na.rm = TRUE
)

comparacion_completa_bitacora <- dplyr::bind_rows(
  lapply(
    comparacion_Dif_Bitacora,
    function(x) x$metricas
  )
)

rownames(comparacion_completa_bitacora) <- NULL

comparacion_completa_bitacora <- comparacion_completa_bitacora |>
  dplyr::mutate(
    Mejora_RMSE = 100 * (
      rmse_baseline_bitacora - RMSE
    ) / rmse_baseline_bitacora
  ) |>
  dplyr::arrange(RMSE)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión encuesta sensibilidad*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

comparacion_sensibilidad_bitacora <- dplyr::bind_rows(
  lapply(
    comparacion_Dif_Bitacora_sensibilidad,
    function(x) x$metricas
  )
) |>
  dplyr::mutate(
    Mejora_RMSE = 100 * (
      rmse_baseline_bitacora - RMSE
    ) / rmse_baseline_bitacora
  ) |>
  dplyr::arrange(RMSE)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Entrega comparación bitacora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

comparacion_sensibilidad_bitacora
comparacion_completa_bitacora

# SHAP ----

diccionario_asignaturas <- c(
  "Asignatura_ing clinica" = "Asignatura A",
  "Asignatura_teoria de la computacion" = "Asignatura B",
  "Asignatura_bioinstrumentacion" = "Asignatura C",
  "Asignatura_inf en salud" = "Asignatura D",
  "Asignatura_paradigmas de programacion" = "Asignatura E"
)

# Teniendo los modelos ahora hay que ver el shap.

#'* Función *


explicar_modelo <- function(resultados, fila = 1, top = 10){
  datos <- na.omit(resultados$datos)
  
  x <- datos[, !(names(resultados$datos) %in% resultados$objetivo)]
  y <- datos[[resultados$objetivo]]
  
  explainer <- explain(
    model = resultados$algoritmo,
    data = x,
    y = y,
    label = resultados$metodo,
    verbose = FALSE
  )
  
  ### ### ### ###
  # Importancia #
  ### ### ### ###
  
  mp <- model_parts(
    explainer,
    type = "difference"
  )
  
  mp_plot <- mp |>
    dplyr::filter(
      !variable %in% c("_baseline_", "_full_model_")
    ) |>
    dplyr::group_by(variable) |>
    dplyr::summarise(
      dropout_loss = mean(dropout_loss),
      .groups = "drop"
    ) |>
    dplyr::slice_max(
      order_by = dropout_loss,
      n = top
    )
  
  grafico_mp <- ggplot(
    mp_plot,
    aes(reorder(variable, dropout_loss),dropout_loss)) +
    geom_col() +
    coord_flip() +
    labs( x = "", y = "Importancia (Dropout Loss)" , title = "Grafica de Importancia")
  
  ## ## ##
  # SHAP #
  ## ## ##
  
  # shap <- predict_parts(
  #   explainer,
  #   new_observation = x[fila, ],
  #   type = "shap"
  # )
  # 
  # grafico_shap <- plot(shap)
  # print(plot(shap))
  
  shap <- predict_parts(
    explainer,
    new_observation = x,
    type = "shap"
  )
  grafico_shap <- plot(shap)
  
  ### ## ## ### 
  #  Beeswarm #
  ### ## ## ###
  
  # grafico_beeswarm <- shap |>
  #   filter(!variable %in% c("_baseline_", "_full_model_")) |>
  #   ggplot(
  #     aes(
  #       x = contribution,
  #       y = reorder(variable, contribution),
  #     )
  #   ) +
  #   geom_jitter(
  #     height = 0.2,
  #     alpha = 0.5
  #   ) +
  #   labs(
  #     x = "Valor SHAP",
  #     y = "",
  #     title = "SHAP Beeswarm"
  #   )
  
  shap_filtrado <- shap |>
    filter(
      !variable %in% c("*baseline*", "*full_model*")
    )
  
  top_shap <- shap_filtrado |>
    group_by(variable) |>
    summarise(
      importancia = mean(abs(contribution), na.rm = TRUE),
      .groups = "drop"
    ) |>
    slice_max(
      order_by = importancia,
      n = top
    )
  
  shap_top <- shap_filtrado |>
    filter(variable %in% top_shap$variable)
  
  grafico_beeswarm <- shap_top |>
    ggplot(
      aes(
        x = contribution,
        y = reorder(variable, contribution)
      )
    ) +
    geom_jitter(
      height = 0.2,
      alpha = 0.5
    ) +
    geom_vline(
      xintercept = 0,
      linetype = 2
    ) +
    labs(
      x = "Contribución SHAP",
      y = "",
      title = paste("SHAP Beeswarm - Top", top, "variables")
    ) +
    theme_minimal()
  
  
  ## ## ## ## 
  # entrega #
  ## ## ## ##
  
  list(
    importancia = mp,
    shap = shap,
    grafico_mp = grafico_mp,
    grafico_shad = grafico_shap,
    grafico_beeswarm = grafico_beeswarm
  )
}

graficar_shap <- function(resultados, top = 10, diccionario_asignaturas = NULL){
  
  datos <- na.omit(resultados$datos)
  
  X <- datos |>
    dplyr::select(
      -dplyr::all_of(resultados$objetivo)
    )
  
  pred_fun <- function(object, X){
    predict(object, newdata = X)
  }
  
  shap <- kernelshap::kernelshap(
    resultados$algoritmo,
    X = X,
    bg_X = X,
    pred_fun = pred_fun
  )
  
  sv <- shapviz::shapviz(shap)
  
  grafico <- shapviz::sv_importance(
    sv,
    kind = "beeswarm",
    max_display = top
  ) +
    scale_y_discrete(
      labels = function(x) {
        dplyr::recode(x, !!!nombres_variables, .default = x)
      }
    ) +
    labs(
      x = "Valor SHAP"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 14)
    )
  
  if (!is.null(diccionario_asignaturas)) {
    grafico <- grafico +
      scale_y_discrete(
        labels = function(x) {
          dplyr::recode(
            x,
            !!!diccionario_asignaturas,
            .default = x
          )
        }
      )
  }
  
  return(grafico)
}

modelo_pls <- comparacion_Dif_Encuesta[["pls"]]$algoritmo
modelo_pls$bestTune
modelo_pls$finalModel

coef_pls <- coef( modelo_pls$finalModel, ncomp = modelo_pls$bestTune$ncomp )
coef_pls <- data.frame( Variable = dimnames(coef_pls)[[1]], Coeficiente = as.numeric(coef_pls[, 1, 1]) ) |>
  dplyr::arrange(desc(abs(Coeficiente)))

coef_pls


modelo_earth <- comparacion_Dif_Bitacora[["earth"]]$algoritmo
modelo_earth$bestTune
modelo_earth$finalModel

earth::evimp(modelo_earth$finalModel)

SHAP_EARTH <- graficar_shap(
  comparacion_Dif_Bitacora$earth,
  top = 10,
  diccionario_asignaturas = diccionario_asignaturas
)

ggsave(
  filename = "Shap_Beeswarm_Bitacora_Earth.png",
  SHAP_EARTH,
  width = 10,
  height = 6,
  dpi = 300
)


SHAP_EARTH <- SHAP_EARTH +
  theme_minimal(base_size = 14) +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    legend.text = element_text(size = 12),
    plot.title = element_text(size = 14)
  )

ggsave(
  "Shap_Beeswarm_Bitacora_Earth",
  SHAP_EARTH,
  width = 10,
  height = 6,
  dpi = 300,
  
)

# SHAP_PLS <- graficar_shap(
#   comparacion_Dif_Encuesta$pls
# )
# 
# SHAP_GLMNET <- graficar_shap(
#   comparacion_Dif_Encuesta$glmnet
# )
# 
# SHAP_Ranger <- graficar_shap(
#   comparacion_Dif_Bitacora$ranger
# )
# 
# SHAP_RF <- graficar_shap(
#   comparacion_Dif_Bitacora$rf
# )

#' #'* Entrega de datos dif *
#' 
#' save(
#'   SHAP_PLS,
#'   SHAP_GLMNET,
#'   SHAP_Ranger,
#'   SHAP_RF,
#'   file = "Datos_Shap.RData"
#' )


# Cluster ====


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
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    Cobertura_Encuesta = N_Encuesta / N_Asignaturas,
    Cobertura_Bitacora = N_Bitacora / N_Asignaturas
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Cobertura*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Datos finales para clustering*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Encuesta:
# la media se elimina porque es ~0 por construcción
cluster_encuesta <- tabla_cluster |>
  dplyr::select(
    ID,
    Dif_Encuesta_SD
  )

datos_cluster_encuesta <- cluster_encuesta |>
  dplyr::select(
    Dif_Encuesta_SD
  )

# Bitácora:
# se conserva media + dispersión
cluster_bitacora <- tabla_cluster |>
  dplyr::filter(
    Cobertura_Bitacora >= 0.80
  ) |>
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
  scale()|>
  as.data.frame()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Redundancia*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

redunduancia_bitacora <- cor(
  cluster_bitacora |>
    dplyr::select(-ID),
  use = "pairwise.complete.obs",
  method = "spearman"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Visualización del valor K*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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


k_encuesta <- evaluar_k( datos_cluster_encuesta )
k_bitacora <- evaluar_k( datos_cluster_bitacora )

k_encuesta
k_bitacora

# Cluster - Caractarización de los estudiantes ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Valores para la caracterización de los cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Cluster - Pruebas de los datos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' *Pruebas utilizando Wilcox-Test / Datos Ordinales*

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


#' *Prueba de Ficher / Datos Categoricos*

variables_categoricas <- c(
  "Factor_Salud",
  "Responsabilidad_Cuidado",
  "Responsabilidad_Financiera",
  "Factor_Viaje",
  "Factor_Financiamiento",
  "Factor_Establecimiento_Escolar",
  "Carrera",
  "Nivel"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Funciones de Prueba*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

pruebas_numericas_cluster <- function(datos, variables) {
  set.seed(10403)
  n_clusters <- dplyr::n_distinct(datos$Cluster)
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      formula <- as.formula(
        paste(variable, "~ Cluster")
      )
      
      if (n_clusters == 2) {
        
        prueba <- wilcox.test(
          formula,
          data = datos,
          exact = FALSE
        )
        
        data.frame(
          Variable = variable,
          Prueba = "Wilcoxon",
          Estadistico = unname(prueba$statistic),
          P_value = prueba$p.value
        )
        
      } else {
        
        prueba <- kruskal.test(
          formula,
          data = datos
        )
        
        data.frame(
          Variable = variable,
          Prueba = "Kruskal-Wallis",
          Estadistico = unname(prueba$statistic),
          P_value = prueba$p.value
        )
      }
    }
  )
  
  resultados <- dplyr::bind_rows(resultados)
  
  resultados$P_ajustado <- p.adjust(
    resultados$P_value,
    method = "BH"
  )
  
  return(resultados)
}

pruebas_categoricas_cluster <- function(datos, variables) {
  
  set.seed(10403)
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      tabla <- table(
        datos[[variable]],
        datos$Cluster
      )
      
      prueba <- fisher.test(
        tabla,
        simulate.p.value = TRUE,
        B = 100000
      )
      
      data.frame(
        Variable = variable,
        Prueba = "Fisher",
        Estadistico = NA_real_,
        P_value = prueba$p.value
      )
    }
  )
  
  dplyr::bind_rows(resultados)
}

efectos_cluster <- function(datos, variables) {
  
  n_clusters <- dplyr::n_distinct(datos$Cluster)
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      formula <- as.formula(
        paste(variable, "~ Cluster")
      )
      
      if (n_clusters == 2) {
        
        efecto <- effectsize::rank_biserial(
          formula,
          data = datos
        )
        
        data.frame(
          Variable = variable,
          Metodo = "Rank-biserial",
          Efecto = efecto$r_rank_biserial,
          IC_Inferior = efecto$CI_low,
          IC_Superior = efecto$CI_high
        )
        
      } else {
        
        efecto <- effectsize::rank_epsilon_squared(
          formula,
          data = datos
        )
        
        data.frame(
          Variable = variable,
          Metodo = "Epsilon cuadrado",
          Efecto = efecto$rank_epsilon_squared,
          IC_Inferior = efecto$CI_low,
          IC_Superior = efecto$CI_high
        )
      }
    }
  )
  
  dplyr::bind_rows(resultados)
}

# Cluster Encuesta - Selección K ====

set.seed(10403)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *K a utilizar*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Encuesta
pam_encuesta <- cluster::pam(
  datos_cluster_encuesta,
  k = 2
)

cluster_encuesta$Cluster <-
  factor(pam_encuesta$clustering)

# comparación de la distribución
tabla_dist_encuesta <- table(cluster_encuesta$Cluster)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Grafico de silueta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

sil_encuesta <- cluster::silhouette(
  pam_encuesta$clustering,
  dist(datos_cluster_encuesta)
)

mean(sil_encuesta[, "sil_width"])


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Que significa cada cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

cluster_encuesta |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_SD = mean(Dif_Encuesta_SD),
    Mediana_SD = median(Dif_Encuesta_SD),
    Min_SD = min(Dif_Encuesta_SD),
    Max_SD = max(Dif_Encuesta_SD),
    .groups = "drop"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Visualización de los cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

graf_dis_encuesta <- ggplot(
  cluster_encuesta,
  aes( x = Dif_Encuesta_SD, y = 0, color = Cluster ) ) +
  geom_jitter( height = 0.08, width = 0, size = 3, alpha = 0.8 ) +
  labs( x = "Desviación estándar de la discrepancia (horas)", y = NULL, color = "Cluster" ) +
  theme_minimal() +
  theme( axis.text.y = element_blank(), axis.ticks.y = element_blank(), panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank() )

graf_dis_encuesta_V2 <- ggplot(
  cluster_encuesta,
  aes( x = Dif_Encuesta_SD, y = Cluster, color = Cluster ) ) +
  geom_jitter( height = 0.12, width = 0, size = 3, alpha = 0.8 ) +
  geom_vline( xintercept = (4.59 + 5.01) / 2, linetype = "dashed" ) +
  labs( x = "Desviación estándar de la discrepancia (horas)", y = "Cluster", color = "Cluster" ) +
  theme_minimal()

# Cluster Encuesta - creación de cluster ====

set.seed(10403)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Caracterización de los cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
datos_cluster_encuesta_caracteristicas <- cluster_encuesta |>
  dplyr::select(ID, Cluster) |>
  dplyr::left_join(
    caracteristicas_estudiantes,
    by = "ID"
  )


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Resumen del cluster sobre n, Media_Dif, Mediana_Dif, y SD_Dif*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


resumen_cluster_encuesta <- cluster_encuesta |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    # Media_Dif = mean(Dif_Encuesta_Media),
    # Mediana_Dif = median(Dif_Encuesta_Media),
    SD_Dif = mean(Dif_Encuesta_SD),
    .groups = "drop"
  )

# Resumen media de los valores caracteristicas
resumen_caracteristicas_encuesta <-
  datos_cluster_encuesta_caracteristicas |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    Nota = 
      mean(Nota, na.rm = TRUE),
    Carga_Percibida = 
      mean(Carga_Percibida, na.rm = TRUE),
    Dificultad = 
      mean(Dificultad, na.rm = TRUE),
    Importancia = 
      mean(Importancia, na.rm = TRUE),
    Motivacion = 
      mean(Motivacion, na.rm = TRUE),
    Dedicacion_Rendimiento = 
      mean(Dedicacion_Rendimiento, na.rm = TRUE),
    Estres_percibido = 
      mean(Estres_percibido, na.rm = TRUE),
    Tiempo_Insuficiente =
      mean(Tiempo_Insuficiente, na.rm = TRUE),
    Semestre_Abrumador =
      mean(Semestre_Abrumador, na.rm = TRUE),
    .groups = "drop"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Pruebas de caracteristica Wilcom y Ficher*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

set.seed(10403)

resultados_encuesta_numericos <- pruebas_numericas_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_comparar
)

set.seed(10403)

resultados_encuesta_categoricos <- pruebas_categoricas_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_categoricas
)

resultados_cluster_encuesta <- dplyr::bind_rows(
  resultados_encuesta_numericos,
  resultados_encuesta_categoricos
) |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

resultados_cluster_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Distrubución de las carreras de los estudiantes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_carrera_encuesta <- datos_cluster_encuesta_caracteristicas |>
  dplyr::count(
    Carrera,
    Cluster,
    name = "N"
  ) |>
  dplyr::group_by(Carrera) |>
  dplyr::mutate(
    Total_Carrera = sum(N),
    Porcentaje = N / Total_Carrera * 100
  ) |>
  dplyr::ungroup()

tabla_carrera_encuesta

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisión Asignatura por Cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

asignatura_cluster_encuesta <- tabla_completa_2 |>
  dplyr::inner_join(
    cluster_encuesta |>
      dplyr::select(ID, Cluster),
    by = "ID"
  ) |>
  dplyr::filter(
    !is.na(Asignatura),
    !is.na(Dif_Encuesta)
  ) |>
  dplyr::group_by(
    Asignatura,
    Cluster
  ) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(Dif_Encuesta, na.rm = TRUE),
    SD_Dif = sd(Dif_Encuesta, na.rm = TRUE),
    .groups = "drop"
  )

tabla_asignatura_cluster_encuesta <- asignatura_cluster_encuesta |>
  dplyr::select(
    Asignatura,
    Cluster,
    N,
    Media_Dif
  ) |>
  tidyr::pivot_wider(
    names_from = Cluster,
    values_from = c(N, Media_Dif),
    names_prefix = "C"
  ) |>
  dplyr::mutate(
    N_C1 = dplyr::coalesce(N_C1, 0L),
    N_C2 = dplyr::coalesce(N_C2, 0L),
    N_Total = N_C1 + N_C2,
    Prop_C1 = N_C1 / N_Total,
    Prop_C2 = N_C2 / N_Total,
    Diferencia_Clusters = Media_Dif_C2 - Media_Dif_C1
  ) |>
  dplyr::arrange(
    dplyr::desc(N_Total)
  )

tabla_asignatura_cluster_encuesta

#'  *Resumen de las asignaturas dentro de encuesta*

resumen_asignatura_encuesta <- tabla_completa_2 |>
  dplyr::filter(
    !is.na(Asignatura),
    !is.na(Dif_Encuesta)
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media = mean(Dif_Encuesta),
    SD = sd(Dif_Encuesta),
    Min = min(Dif_Encuesta),
    Max = max(Dif_Encuesta),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(N))

print(resumen_asignatura_encuesta, n = Inf)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisión sobre la calidad de los cluster en encuesta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

set.seed(10403)

datos_cb_encuesta <- datos_cluster_encuesta |>
  dplyr::select(Dif_Encuesta_SD) |>
  scale()

cb_encuesta <- clusterboot(
  datos_cb_encuesta,
  B = 1000,
  bootmethod = "boot",
  clustermethod = pamkCBI,
  k = 2,
  seed = 10403
)

cb_encuesta$bootmean
cb_encuesta$bootbrd


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisión algo obsoleta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

efectos_encuesta <- efectos_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_comparar
)





tabla_carrera_encuesta <- table(
  datos_cluster_encuesta_caracteristicas$Carrera,
  datos_cluster_encuesta_caracteristicas$Cluster
)


#'  *Distribución de los niveles de los estudiantes*
tabla_nivel_encuesta <- table(
  datos_cluster_encuesta_caracteristicas$Nivel,
  datos_cluster_encuesta_caracteristicas$Cluster
)


#'  *Distribución dentro de cada carrera y nivel*
dist_carrera_encuesta <- prop.table(
  tabla_carrera_encuesta,
  margin = 1
)
dist_nivel_encuesta <- prop.table(
  tabla_nivel_encuesta,
  margin = 1
)


#'  *Distribución relación carrera-nivel de Encuesta*
car_niv_encuesta <- table(
  datos_cluster_encuesta_caracteristicas$Carrera,
  datos_cluster_encuesta_caracteristicas$Nivel
)

car_niv_dist_encuesta <- prop.table(
  table(
    datos_cluster_encuesta_caracteristicas$Carrera,
    datos_cluster_encuesta_caracteristicas$Nivel
  ),
  margin = 1
)


#' *Evaluación de la relación de las carreras y nivel* 

tabla_carrera_nivel_encuesta <- table(
  factor(datos_cluster_encuesta_caracteristicas$Carrera),
  factor(datos_cluster_encuesta_caracteristicas$Nivel)
)


#'  *Evaluación Cramer*
v_cramer_car_encuesta <- CramerV(tabla_carrera_encuesta)
v_cramer_niv_encuesta <- CramerV(tabla_nivel_encuesta)
v_cramer_car_niv_encuesta <- CramerV(tabla_carrera_nivel_encuesta)

#' *Prueba de la influencia de los valores en el cluster*

efectos_encuesta <- efectos_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_comparar
)


#' *Distribución de los valores de los estudiantes a los clusters*

detalle_cluster_encuesta <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Carrera,
    Nivel,
    Asignatura,
    Dif_Encuesta
  ) |>
  dplyr::left_join(
    cluster_encuesta |>
      dplyr::select(ID, Cluster),
    by = "ID"
  ) |>
  dplyr::filter(
    !is.na(Dif_Encuesta),
    !is.na(Cluster)
  )

#' *La distribución de las asignaturas en los cluster*

asignaturas_cluster_encuesta <- detalle_cluster_encuesta |>
  dplyr::count(
    Asignatura,
    Cluster,
    name = "N"
  ) |>
  tidyr::pivot_wider(
    names_from = Cluster,
    values_from = N,
    values_fill = 0,
    names_prefix = "Cluster_"
  )


#' *Resumen de las asignaturas dentro de los cluster sobre | Media_Dif, Mediana_Dif, SD_Dif*
resumen_asignaturas_encuesta <- detalle_cluster_encuesta |>
  dplyr::group_by(
    Asignatura,
    Cluster
  ) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    Mediana_Dif = median(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    SD_Dif = sd(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    dplyr::desc(abs(Media_Dif))
  )



#' *Resumen en general de las asignaturas*

resumen_general_asignaturas_encuesta <- detalle_cluster_encuesta |>
  dplyr::group_by(Asignatura) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    
    Media_Dif = mean(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    
    Mediana_Dif = median(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    
    SD_Dif = sd(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    
    Min = min(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    
    Max = max(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  dplyr::arrange(
    dplyr::desc(Media_Dif)
  )

#' *Resumen de las asignaturas dentro de los cluster*
resumen_asignaturas_encuesta <- detalle_cluster_encuesta |>
  dplyr::group_by(Asignatura, Cluster) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    Media_Dif = mean(Dif_Encuesta, na.rm = TRUE),
    Mediana_Dif = median(Dif_Encuesta, na.rm = TRUE),
    SD_Dif = sd(Dif_Encuesta, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    Asignatura,
    Cluster
  )

#' *Proporción de las asignaturas dentro de los cluster*
proporcion_asignatura_cluster <- detalle_cluster_encuesta |>
  dplyr::distinct(
    ID,
    Asignatura,
    Cluster
  ) |>
  dplyr::count(
    Asignatura,
    Cluster,
    name = "N"
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::mutate(
    Total = sum(N),
    Proporcion = N / Total
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    dplyr::desc(Total),
    Asignatura,
    Cluster
  )


#' *Cocentraciones dentro de los cluster*

# Resumen de la concentración de los estudinates
concentracion_estudiante_encuesta <- detalle_cluster_encuesta |>
  dplyr::group_by(ID, Cluster) |>
  dplyr::summarise(
    
    N_Asignaturas = dplyr::n(),
    
    Media_Dif = mean(Dif_Encuesta,na.rm = TRUE),
    
    SD_Dif = sd( Dif_Encuesta, na.rm = TRUE),
    
    Max_Dif = max( Dif_Encuesta, na.rm = TRUE),
    
    Min_Dif = min( Dif_Encuesta, na.rm = TRUE),
    
    # Mayor discrepancia absoluta
    Max_Absoluta = max( abs(Dif_Encuesta), na.rm = TRUE),
    
    # Promedio de discrepancia absoluta
    Media_Absoluta = mean( abs(Dif_Encuesta), na.rm = TRUE),
    
    # Proporción de asignaturas sobre SCT
    Prop_Positivas = mean( Dif_Encuesta > 0, na.rm = TRUE),
    
    .groups = "drop"
  )

# Resumen de la concentración de los cluster
resumen_concentracion_encuesta <- concentracion_estudiante_encuesta |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    
    Media_Max_Absoluta =
      mean(Max_Absoluta, na.rm = TRUE),
    
    Mediana_Max_Absoluta =
      median(Max_Absoluta, na.rm = TRUE),
    
    Media_Absoluta =
      mean(Media_Absoluta, na.rm = TRUE),
    
    Media_SD =
      mean(SD_Dif, na.rm = TRUE),
    
    Media_Prop_Positivas =
      mean(Prop_Positivas, na.rm = TRUE),
    
    .groups = "drop"
  )



# Cluster Encuesta - Entrega datos ====

# # K de los cluster
# pam_encuesta
# # Distancia de los K
# tabla_dist_encuesta
# #Silueta de los K
# graf_dis_encuesta
# graf_dis_encuesta_V2
# # Caracterización
# datos_cluster_encuesta_caracteristicas
# # Resumen de los cluster
# resumen_cluster_encuesta
# resumen_caracteristicas_encuesta
# # Prueba de Wilcom y Ficher
# pruebas_encuesta
# categoricas_encuesta
# # Distribución de las carreraas y Niveles
# tabla_carrera_encuesta
# tabla_nivel_encuesta
# # Distancia de las carreras y niveles
# dist_carrera_encuesta
# dist_nivel_encuesta
# # Proporción carrera y nivel
# car_niv_encuesta
# car_niv_dist_encuesta
# # Pruebas de Cramer
# v_cramer_car_encuesta
# v_cramer_niv_encuesta
# v_cramer_car_niv_encuesta
# # Efecto de las caracteristicas oridnales
# efectos_encuesta
# # Detalles de los clusters
# detalle_cluster_encuesta
# # Distribución de las asignaturas en los clusters
# asignaturas_cluster_encuesta
# # Resumenes de las asignaturas por cluster y general
# resumen_asignaturas_encuesta
# resumen_general_asignaturas_encuesta
# # Proporcion de las asignaturas
# proporcion_asignatura_cluster
# # Concentración de las asignaturas
# concentracion_estudiante_encuesta
# resumen_concentracion_encuesta


# Cluster Bitácora - Selección K ====

set.seed(10403)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *K a utilizar*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

pam_bitacora <- cluster::pam(
  datos_cluster_bitacora,
  k = 2
)

cluster_bitacora$Cluster <-
  factor(pam_bitacora$clustering)

tabla_dist_bitacora <- table(cluster_bitacora$Cluster)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Grafico de silueta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

sil_bitacora <- cluster::silhouette(
  pam_bitacora$clustering,
  dist(datos_cluster_bitacora)
)

mean(sil_bitacora[, "sil_width"])

grafico_sil_bit <- plot(
  sil_bitacora,
  main = "Silueta - Bitácora"
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Que significa cada cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

cluster_bitacora |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(Dif_Bitacora_Media),
    Mediana_Dif = median(Dif_Bitacora_Media),
    Media_SD = mean(Dif_Bitacora_SD),
    Mediana_SD = median(Dif_Bitacora_SD),
    .groups = "drop"
  )


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Visualización de los cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

graf_dis_bitacora <- ggplot(
  cluster_bitacora,
  aes( x = Dif_Bitacora_Media, y = Dif_Bitacora_SD, color = Cluster ) ) +
  geom_point( size = 3, alpha = 0.8 ) +
  labs( title = "Clusters de discrepancia de la bitacora", x = "Discrepancia media (horas/semana)", y = "Variabilidad de la discrepancia" ) +
  theme_minimal()

# Cluster Bitácora - creación de cluster ====

set.seed(10403)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Caracterización de los cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#  Caracterización de los cluster
datos_cluster_bitacora_caracteristicas <- cluster_bitacora |>
  dplyr::select(ID, Cluster) |>
  dplyr::left_join(
    caracteristicas_estudiantes,
    by = "ID"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Resumen del cluster sobre n, Media_Dif, Mediana_Dif, y SD_Dif*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#  Resumen del cluster sobre n, Media_Dif, Mediana_Dif, y SD_Dif
resumen_cluster_bitacora <- cluster_bitacora |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(Dif_Bitacora_Media),
    Mediana_Dif = median(Dif_Bitacora_Media),
    SD_Dif = mean(Dif_Bitacora_SD),
    .groups = "drop"
  )


#  Resumen media de los valores caracteristicas
resumen_caracteristicas_bitacora <-
  datos_cluster_bitacora_caracteristicas |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    Nota = 
      mean(Nota, na.rm = TRUE),
    Carga_Percibida = 
      mean(Carga_Percibida, na.rm = TRUE),
    Dificultad = 
      mean(Dificultad, na.rm = TRUE),
    Importancia = 
      mean(Importancia, na.rm = TRUE),
    Motivacion = 
      mean(Motivacion, na.rm = TRUE),
    Dedicacion_Rendimiento = 
      mean(Dedicacion_Rendimiento, na.rm = TRUE),
    Estres_percibido = 
      mean(Estres_percibido, na.rm = TRUE),
    Tiempo_Insuficiente =
      mean(Tiempo_Insuficiente, na.rm = TRUE),
    Semestre_Abrumador =
      mean(Semestre_Abrumador, na.rm = TRUE),
    .groups = "drop"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Pruebas de caracteristica Wilcom y Ficher*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

set.seed(10403)

resultados_bitacora_numericos <- pruebas_numericas_cluster(
  datos_cluster_bitacora_caracteristicas,
  variables_comparar
)

set.seed(10403)

resultados_bitacora_categoricos <- pruebas_categoricas_cluster(
  datos_cluster_bitacora_caracteristicas,
  variables_categoricas
)

resultados_cluster_bitacora <- dplyr::bind_rows(
  resultados_bitacora_numericos,
  resultados_bitacora_categoricos
) |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

resultados_cluster_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Distrubución de las carreras de los estudiantes*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

tabla_carrera_bitacora <- datos_cluster_bitacora_caracteristicas |>
  dplyr::count(
    Carrera,
    Cluster,
    name = "N"
  ) |>
  dplyr::group_by(Carrera) |>
  dplyr::mutate(
    Total_Carrera = sum(N),
    Porcentaje = N / Total_Carrera * 100
  ) |>
  dplyr::ungroup()

tabla_carrera_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisión Asignatura por Cluster*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

asignatura_cluster_bitacora <- tabla_completa_2 |>
  dplyr::inner_join(
    cluster_bitacora |>
      dplyr::select(ID, Cluster),
    by = "ID"
  ) |>
  dplyr::filter(
    !is.na(Asignatura),
    !is.na(Dif_Bitacora)
  ) |>
  dplyr::group_by(
    Asignatura,
    Cluster
  ) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(Dif_Bitacora, na.rm = TRUE),
    SD_Dif = sd(Dif_Bitacora, na.rm = TRUE),
    .groups = "drop"
  )

tabla_asignatura_cluster_bitacora <- asignatura_cluster_bitacora |>
  dplyr::select(
    Asignatura,
    Cluster,
    N,
    Media_Dif
  ) |>
  tidyr::pivot_wider(
    names_from = Cluster,
    values_from = c(N, Media_Dif),
    names_prefix = "C"
  ) |>
  dplyr::mutate(
    N_C1 = dplyr::coalesce(N_C1, 0L),
    N_C2 = dplyr::coalesce(N_C2, 0L),
    N_Total = N_C1 + N_C2,
    Prop_C1 = N_C1 / N_Total,
    Prop_C2 = N_C2 / N_Total,
    Diferencia_Clusters = Media_Dif_C2 - Media_Dif_C1
  ) |>
  dplyr::arrange(
    dplyr::desc(N_Total)
  )

tabla_asignatura_cluster_bitacora


#'  *Resumen de las asignaturas dentro de bitacora*


resumen_asignatura_bitacora <- tabla_completa_2 |>
  dplyr::filter(
    !is.na(Asignatura),
    !is.na(Dif_Bitacora)
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media = mean(Dif_Bitacora),
    SD = sd(Dif_Bitacora),
    Min = min(Dif_Bitacora),
    Max = max(Dif_Bitacora),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(N))

print(resumen_asignatura_bitacora, n = Inf)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisar la concentración de las asignaturas dentro de la bitacora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

concentracion_bitacora <- tabla_cluster |>
  dplyr::inner_join(
    cluster_bitacora |>
      dplyr::select(ID, Cluster),
    by = "ID"
  ) |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    
    Maxima_Absoluta_Media =
      mean(Dif_Bitacora_Max_Absoluta, na.rm = TRUE),
    
    Mediana_Maxima_Absoluta =
      median(Dif_Bitacora_Max_Absoluta, na.rm = TRUE),
    
    Discrepancia_Absoluta_Media =
      mean(Dif_Bitacora_Media_Absoluta, na.rm = TRUE),
    
    Mediana_Discrepancia_Absoluta =
      median(Dif_Bitacora_Media_Absoluta, na.rm = TRUE),
    
    SD_Media =
      mean(Dif_Bitacora_SD, na.rm = TRUE),
    
    Proporcion_Positiva =
      mean(Prop_Bitacora_Positiva, na.rm = TRUE),
    
    .groups = "drop"
  )

concentracion_bitacora

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisión sobre la calidad de los cluster en encuesta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

set.seed(10403)

datos_cb_bitacora <- datos_cluster_bitacora |>
  dplyr::select(
    Dif_Bitacora_Media,
    Dif_Bitacora_SD
  ) |>
  scale()

cb_bitacora <- clusterboot(
  datos_cb_bitacora,
  B = 1000,
  bootmethod = "boot",
  clustermethod = pamkCBI,
  k = 2,
  seed = 10403
)

cb_bitacora$bootmean
cb_bitacora$bootbrd

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Revisión algo obsoleta*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#'  *Distrubución de las carreras de los estudiantes*
tabla_carrera_bitacora <- table(
  factor(datos_cluster_bitacora_caracteristicas$Carrera),
  factor(datos_cluster_bitacora_caracteristicas$Cluster)
)

#'  *Distribución de los niveles de los estudiantes*
tabla_nivel_bitacora <- table(
  datos_cluster_bitacora_caracteristicas$Nivel,
  datos_cluster_bitacora_caracteristicas$Cluster
)


#'  *Distribución dentro de cada carrera y nive*
dist_carrera_bitacora <- prop.table(
  tabla_carrera_bitacora,
  margin = 1
)

dist_nivel_bitacora <- prop.table(
  tabla_nivel_bitacora,
  margin = 1
)


#'  *Distribución relación carrera-nivel de Encuesta*

car_niv_bitacora <- table(
  datos_cluster_bitacora_caracteristicas$Carrera,
  datos_cluster_bitacora_caracteristicas$Nivel
)

car_niv_dist_bitacora <- prop.table(
  table(
    datos_cluster_bitacora_caracteristicas$Carrera,
    datos_cluster_bitacora_caracteristicas$Nivel
  ),
  margin = 1
)

#'  *Evaluación de la relación de las carreras y nivel* 


tabla_carrera_nivel_bitacora <- table(
  factor(datos_cluster_bitacora_caracteristicas$Carrera),
  factor(datos_cluster_bitacora_caracteristicas$Nivel)
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#'  *Evaluación Cramer*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

v_cramer_car_bitacora <- CramerV(tabla_carrera_bitacora)
v_cramer_niv_bitacora <- CramerV(tabla_nivel_bitacora)
v_cramer_car_niv_bitacora <- CramerV(tabla_carrera_nivel_bitacora)


#'  *Prueba de la influencia de los valores en el cluster*
efectos_bitacora <- efectos_cluster(
  datos_cluster_bitacora_caracteristicas,
  variables_comparar
)


#'  *Distribución de los valores de los estudiantes a los clusters*
detalle_cluster_bitacora <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Carrera,
    Nivel,
    Asignatura,
    Dif_Bitacora
  ) |>
  dplyr::left_join(
    cluster_bitacora |>
      dplyr::select(ID, Cluster),
    by = "ID"
  ) |>
  dplyr::filter(
    !is.na(Dif_Bitacora),
    !is.na(Cluster)
  )


#'  *La distribución de las asignaturas en los cluster*
asignaturas_cluster_bitacora <- detalle_cluster_bitacora |>
  dplyr::count(
    Asignatura,
    Cluster,
    name = "N"
  ) |>
  tidyr::pivot_wider(
    names_from = Cluster,
    values_from = N,
    values_fill = 0,
    names_prefix = "Cluster_"
  )


#'  *Resumen de las asignaturas dentro de los cluster sobre | Media_Dif, Mediana_Dif, SD_Dif*
resumen_asignaturas_bitacora <- detalle_cluster_bitacora |>
  dplyr::group_by(
    Asignatura,
    Cluster
  ) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    Mediana_Dif = median(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    SD_Dif = sd(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    dplyr::desc(abs(Media_Dif))
  )


#'  *Resumen en general de las asignaturas*
resumen_general_asignaturas_bitacora <- detalle_cluster_bitacora |>
  dplyr::group_by(Asignatura) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    
    Media_Dif = mean(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    
    Mediana_Dif = median(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    
    SD_Dif = sd(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    
    Min = min(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    
    Max = max(
      Dif_Bitacora,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  dplyr::arrange(
    dplyr::desc(Media_Dif)
  )


#'  *Resumen de las asignaturas dentro de los cluster*
asignatura_cluster_bitacora <- detalle_cluster_bitacora |>
  dplyr::group_by(Asignatura, Cluster) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    Media_Dif = mean(Dif_Bitacora, na.rm = TRUE),
    Mediana_Dif = median(Dif_Bitacora, na.rm = TRUE),
    SD_Dif = sd(Dif_Bitacora, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    Asignatura,
    Cluster
  )


#'  *Proporción de las asignaturas dentro de los cluster*
proporcion_asignatura_cluster <- detalle_cluster_bitacora |>
  dplyr::distinct(
    ID,
    Asignatura,
    Cluster
  ) |>
  dplyr::count(
    Asignatura,
    Cluster,
    name = "N"
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::mutate(
    Total = sum(N),
    Proporcion = N / Total
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    dplyr::desc(Total),
    Asignatura,
    Cluster
  )


#'  *Cocentraciones dentro de los cluster*
#  Resumen de la concentración de los estudinates
concentracion_estudiante_bitacora <- detalle_cluster_bitacora |>
  dplyr::group_by(ID, Cluster) |>
  dplyr::summarise(
    
    N_Asignaturas = dplyr::n(),
    
    Media_Dif = mean(Dif_Bitacora,na.rm = TRUE),
    
    SD_Dif = sd( Dif_Bitacora, na.rm = TRUE),
    
    Max_Dif = max( Dif_Bitacora, na.rm = TRUE),
    
    Min_Dif = min( Dif_Bitacora, na.rm = TRUE),
    
    # Mayor discrepancia absoluta
    Max_Absoluta = max( abs(Dif_Bitacora), na.rm = TRUE),
    
    # Promedio de discrepancia absoluta
    Media_Absoluta = mean( abs(Dif_Bitacora), na.rm = TRUE),
    
    # Proporción de asignaturas sobre SCT
    Prop_Positivas = mean( Dif_Bitacora > 0, na.rm = TRUE),
    
    .groups = "drop"
  )


#  Resumen de la concentración de los cluster
resumen_concentracion_bitacora <- concentracion_estudiante_bitacora |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    
    Media_Max_Absoluta =
      mean(Max_Absoluta, na.rm = TRUE),
    
    Mediana_Max_Absoluta =
      median(Max_Absoluta, na.rm = TRUE),
    
    Media_Absoluta =
      mean(Media_Absoluta, na.rm = TRUE),
    
    Media_SD =
      mean(SD_Dif, na.rm = TRUE),
    
    Media_Prop_Positivas =
      mean(Prop_Positivas, na.rm = TRUE),
    
    .groups = "drop"
  )

#'  *Casos Raros*

asignatura_extrema <- detalle_cluster_bitacora |>
  dplyr::group_by(ID) |>
  dplyr::slice_max(
    order_by = abs(Dif_Bitacora),
    n = 1,
    with_ties = FALSE
  ) |>
  dplyr::ungroup() |>
  dplyr::select(
    ID,
    Cluster,
    Asignatura,
    Dif_Bitacora
  ) |>
  dplyr::arrange(
    Cluster,
    dplyr::desc(abs(Dif_Bitacora))
  )

#  Asignatura_ extrema en los clusteres
asignaturas_extremas_cluster <- asignatura_extrema |>
  dplyr::count(
    Cluster,
    Asignatura,
    sort = TRUE
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Comprobación de las semanas*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Semana_Prueba_Spear <- cor.test(
  datos_modelo_bitacora$Semanas_Registradas,
  datos_modelo_bitacora$Dif_Bitacora,
  method = "spearman",
  exact = FALSE
)

Semana_Resumen_MMS<-datos_modelo_bitacora |>
  group_by(Semanas_Registradas) |>
  summarise(
    N = n(),
    Media_Dif = mean(Dif_Bitacora, na.rm = TRUE),
    Mediana_Dif = median(Dif_Bitacora, na.rm = TRUE),
    SD_Dif = sd(Dif_Bitacora, na.rm = TRUE),
    .groups = "drop"
  )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Coberturas de las semanas de la bitácora*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Semana_Cobertura_Estudiante <- datos_modelo_bitacora |>
#   group_by(ID) |>
#   summarise(
#     Semanas_Media = mean(Semanas_Registradas, na.rm = TRUE),
#     Semanas_Mediana = median(Semanas_Registradas, na.rm = TRUE),
#     Semanas_Min = min(Semanas_Registradas, na.rm = TRUE),
#     Semanas_Max = max(Semanas_Registradas, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# Semana_Cobertura_Cluster <- datos_cluster_bitacora_caracteristicas |>
#   select(ID, Cluster) |>
#   left_join(cobertura_estudiante, by = "ID")
# 
# Semana_Resumen_Cluster <- Semana_Cobertura_Cluster |>
#   group_by(Cluster) |>
#   summarise(
#     N = n(),
#     Media_Semanas = mean(Semanas_Media),
#     Mediana_Semanas = median(Semanas_Mediana),
#     Media_Min = mean(Semanas_Min),
#     Media_Max = mean(Semanas_Max),
#     .groups = "drop"
#   )
# 
# Semana_Prueba_Wilcox <- wilcox.test(
#   Semanas_Mediana ~ Cluster,
#   data = cobertura_cluster,
#   exact = FALSE
# )
# # Entrega de datos
# 
# Semana_Prueba_Spear
# Semana_Resumen_MMS
# Semana_Cobertura_Estudiante
# Semana_Resumen_Cluster
# Semana_Prueba_Wilcox

# Cluster Bitácora - Entrega ----
# # K de los cluster
# pam_bitacora
# # Distancia de los K
# tabla_dist_bitacora
# #Silueta de los K
# sil_bitacora
# grafico_sil_bit
# graf_dis_bitacora
# # Caracterización
# datos_cluster_bitacora_caracteristicas
# # Resumen de los cluster
# resumen_cluster_bitacora
# resumen_caracteristicas_bitacora
# # Prueba de Wilcom y Ficher
# pruebas_bitacora
# categoricas_bitacora
# # Distribución de las carreraas y Niveles
# tabla_carrera_bitacora
# tabla_nivel_bitacora
# # Distancia de las carreras y niveles
# dist_carrera_bitacora
# dist_nivel_bitacora
# # Proporción carrera y nivel
# car_niv_bitacora
# car_niv_dist_bitacora
# # Pruebas de Cramer
# v_cramer_car_bitacora
# v_cramer_niv_bitacora
# v_cramer_car_niv_bitacora
# # Efecto de las caracteristicas oridnales
# efectos_bitacora
# # Detalles de los clusters
# detalle_cluster_bitacora
# # Distribución de las asignaturas en los clusters
# asignaturas_cluster_bitacora
# # Resumenes de las asignaturas por cluster y general
# resumen_asignaturas_bitacora
# resumen_general_asignaturas_bitacora
# # Proporcion de las asignaturas
# proporcion_asignatura_cluster
# # Concentración de las asignaturas
# concentracion_estudiante_bitacora
# resumen_concentracion_bitacora
# # Casos raros
# asignatura_extrema
# asignaturas_extremas_cluster

# Graficos para el cluster ====

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Grafico de selección K*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

datos_k <- dplyr::bind_rows(
  k_encuesta |>
    dplyr::mutate(Fuente = "Encuesta"),
  
  k_bitacora |>
    dplyr::mutate(Fuente = "Bitácora")
)

grafico_k <- ggplot(
  datos_k,
  aes(
    x = K,
    y = Silueta,
    group = Fuente,
    linetype = Fuente,
    shape = Fuente
  )
) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(
    breaks = 2:6
  ) +
  labs(
    x = "Número de clusters (K)",
    y = "Silueta promedio",
    title = "Selección del número de clusters"
  ) +
  theme_minimal()

grafico_k

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Grafico individuales de K*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ggplot(k_encuesta, aes(K, Silueta)) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 2:6) +
  labs(
    title = "Selección del número de clusters - Encuesta",
    x = "Número de clusters (K)",
    y = "Silueta promedio"
  ) +
  theme_minimal()

ggplot(k_bitacora, aes(K, Silueta)) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 2:6) +
  labs(
    title = "Selección del número de clusters - Encuesta",
    x = "Número de clusters (K)",
    y = "Silueta promedio"
  ) +
  theme_minimal()

# P-Value y tamaño de efecto

tabla_pruebas_bitacora <- pruebas_bitacora |>
  dplyr::left_join(
    efectos_bitacora,
    by = "Variable"
  )

tabla_pruebas_encuesta <- pruebas_encuesta |>
  dplyr::left_join(
    efectos_encuesta,
    by = "Variable"
  )


#' *Gráficos distribución de cluster según carrera*

# Carrera Encuesta

ggplot(
  tabla_carrera_encuesta,
  aes(
    x = Carrera,
    y = Porcentaje,
    fill = Cluster
  )
) +
  geom_col() +
  geom_text(
    aes(
      label = paste0(
        sprintf("%.1f", Porcentaje),
        "%\n(n=", N, ")"
      )
    ),
    position = position_stack(vjust = 0.5),
    size = 3.5
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    breaks = seq(0, 100, 25),
    limits = c(0, 100)
  ) +
  labs(
    title = "Distribución de los clusters según carrera - Encuesta",
    x = "Carrera",
    y = "Proporción",
    fill = "Cluster"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      size = 12
    )
  )

# Carrera Bitacoras

ggplot(
  tabla_carrera_bitacora,
  aes(
    x = Carrera,
    y = Porcentaje,
    fill = Cluster
  )
) +
  geom_col() +
  geom_text(
    aes(
      label = paste0(
        sprintf("%.1f", Porcentaje),
        "%\n(n=", N, ")"
      )
    ),
    position = position_stack(vjust = 0.5),
    size = 3.5
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    breaks = seq(0, 100, 25),
    limits = c(0, 100)
  ) +
  labs(
    title = "Distribución de los clusters según carrera - Bitácora",
    x = "Carrera",
    y = "Proporción",
    fill = "Cluster"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      size = 12
    )
  )

#Asignaturas Carreras

asignaturas_extremas_cluster |>
  dplyr::filter(n >= 2) |>
  ggplot(
    aes(
      x = reorder(Asignatura, n),
      y = n,
      fill = Cluster
    )
  ) +
  geom_col(
    position = "dodge"
  ) +
  coord_flip() +
  labs(
    title = "Asignaturas asociadas a las mayores discrepancias individuales",
    x = "Asignatura",
    y = "Número de estudiantes",
    fill = "Cluster"
  ) +
  theme_minimal()

#Prueba

tabla_asignatura_cluster_bitacora <- asignatura_cluster_bitacora |>
  dplyr::select(
    Asignatura,
    Cluster,
    N,
    Media_Dif
  ) |>
  tidyr::pivot_wider(
    names_from = Cluster,
    values_from = c(N, Media_Dif),
    names_glue = "{.value}_C{Cluster}"
  ) |>
  dplyr::mutate(
    Diferencia_Clusters =
      Media_Dif_C2 - Media_Dif_C1
  ) |>
  dplyr::arrange(
    dplyr::desc(abs(Diferencia_Clusters))
  )

tabla_asignatura_cluster_bitacora <- tabla_asignatura_cluster_bitacora |>
  dplyr::mutate(
    N_Total = N_C1 + N_C2,
    Prop_C1 = N_C1 / N_Total,
    Prop_C2 = N_C2 / N_Total,
    Diferencia_Clusters =
      Media_Dif_C2 - Media_Dif_C1
  )

tabla_asignatura_cluster_bitacora <- tabla_asignatura_cluster_bitacora |>
  select(
    Asignatura,
    N_Total,
    N_C1,
    N_C2,
    Prop_C1,
    Prop_C2,
    Media_Dif_C1,
    Media_Dif_C2,
    Diferencia_Clusters
  )

tabla_asignatura_cluster_bitacora_reducida <-
  tabla_asignatura_cluster_bitacora |>
  dplyr::filter(
    N_C1 >= 3,
    N_C2 >= 3
  ) |>
  dplyr::arrange(
    dplyr::desc(abs(Diferencia_Clusters))
  )

tabla_asignatura_cluster_bitacora_reducida
tabla_asignatura_cluster_bitacora

# Prueba 2
# 
# tabla_asignatura_cluster_encuesta <- asignaturas_cluster_encuesta |>
#   dplyr::select(
#     Asignatura,
#     Cluster,
#     N,
#     Media_Dif
#   ) |>
#   tidyr::pivot_wider(
#     names_from = Cluster,
#     values_from = c(N, Media_Dif),
#     names_glue = "{.value}_C{Cluster}"
#   ) |>
#   dplyr::mutate(
#     Diferencia_Clusters =
#       Media_Dif_C2 - Media_Dif_C1
#   ) |>
#   dplyr::arrange(
#     dplyr::desc(abs(Diferencia_Clusters))
#   )
# 
# tabla_asignatura_cluster_encuesta <- tabla_asignatura_cluster_encuesta |>
#   dplyr::mutate(
#     N_Total = N_C1 + N_C2,
#     Prop_C1 = N_C1 / N_Total,
#     Prop_C2 = N_C2 / N_Total,
#     Diferencia_Clusters =
#       Media_Dif_C2 - Media_Dif_C1
#   )
# 
# tabla_asignatura_cluster_encuesta <- tabla_asignatura_cluster_encuesta |>
#   select(
#     Asignatura,
#     N_Total,
#     N_C1,
#     N_C2,
#     Prop_C1,
#     Prop_C2,
#     Media_Dif_C1,
#     Media_Dif_C2,
#     Diferencia_Clusters
#   )
# 
# tabla_asignatura_cluster_encuesta_reducida <-
#   tabla_asignatura_cluster_encuesta |>
#   dplyr::filter(
#     N_C1 >= 3,
#     N_C2 >= 3
#   ) |>
#   dplyr::arrange(
#     dplyr::desc(abs(Diferencia_Clusters))
#   )
# 
# tabla_asignatura_cluster_encuesta_reducida
# tabla_asignatura_cluster_encuesta
# 
# tabla_asignatura_cluster_encuesta <- asignatura_cluster_encuesta |>
#   dplyr::select(
#     Asignatura,
#     Cluster,
#     N,
#     Media_Dif
#   ) |>
#   tidyr::pivot_wider(
#     names_from = Cluster,
#     values_from = c(N, Media_Dif),
#     names_glue = "C{Cluster}_{.value}"
#   ) |>
#   dplyr::rename(
#     C1_N = C1_N,
#     C1_Media = C1_Media_Dif,
#     C2_N = C2_N,
#     C2_Media = C2_Media_Dif
#   ) |>
#   dplyr::arrange(
#     dplyr::desc(pmax(C1_Media, C2_Media, na.rm = TRUE))
#   )
# 
# tabla_asignatura_cluster_bitacora <- asignatura_cluster_encuesta |>
#   dplyr::select(
#     Asignatura,
#     Cluster,
#     N,
#     Media_Dif
#   ) |>
#   tidyr::pivot_wider(
#     names_from = Cluster,
#     values_from = c(N, Media_Dif),
#     names_glue = "C{Cluster}_{.value}"
#   ) |>
#   dplyr::rename(
#     C1_N = C1_N,
#     C1_Media = C1_Media_Dif,
#     C2_N = C2_N,
#     C2_Media = C2_Media_Dif
#   ) |>
#   dplyr::arrange(
#     dplyr::desc(pmax(C1_Media, C2_Media, na.rm = TRUE))
#   )
# 
# tabla_asignatura_cluster_encuesta
# tabla_asignatura_cluster_bitacora

# Entrega de datos 4 ====

save(
  redunduancia_encuesta,
  redunduancia_bitacora,
  # K para los cluster
  k_encuesta,
  k_bitacora,
  # Pam de encuesta
  tabla_dist_encuesta_4,
  tabla_dist_encuesta_2,
  tabla_dist_bitacora,
  # Grafico de distribución
  graf_dis_encuesta_4,
  graf_dis_encuesta,
  graf_dis_bitacora,
  #Caso Curioso
  cluster_caso_curioso,
  # Clusters
  cluster_encuesta,
  cluster_bitacora,
  # Resumen
  resumen_cluster_encuesta,
  resumen_cluster_bitacora,
  # Pruebas Wilcox
  pruebas_encuesta,
  pruebas_bitacora,
  # Pruebas Ficher
  categoricas_encuesta,
  categoricas_bitacora,
  # Tabla carrera-nivel
  tabla_carrera_encuesta,
  tabla_carrera_bitacora,
  tabla_nivel_encuesta,
  tabla_nivel_bitacora,
  # Distribución carrera nivel
  dist_carrera_encuesta,
  dist_carrera_bitacora,
  dist_nivel_encuesta,
  dist_nivel_bitacora,
  # Relación Carreca Nivel
  carr_niv_encuesta,
  car_niv_dist_encuesta,
  carr_niv_bitacora,
  car_niv_dist_bitacora,
  # V de cramer
  v_cramer_car_encuesta,
  v_cramer_car_bitacora,
  v_cramer_niv_encuesta,
  v_cramer_niv_bitacora,
  v_cramer_car_niv_encuesta,
  v_cramer_car_niv_bitacora,
  # Tamaño de los efectos
  efectos_encuesta,
  efectos_bitacora,
  # ditribución asgnatura por cluster
  asignaturas_cluster_encuesta,
  asignaturas_cluster_bitacora,
  # resumen de las asignaturas
  resumen_asignaturas_encuesta,
  resumen_asignaturas_bitacora,
  resumen_general_asignaturas_encuesta,
  resumen_general_asignaturas_bitacora,
  # Proporción
  asignatura_cluster_encuesta,
  asignatura_cluster_bitacora,
  proporcion_asignatura_cluster,
  # Concrentracióm
  # resumen_concentracion,
  # Asigaturas extremas
  asignaturas_extremas_cluster,
  file = "datos_cluster.RData"
)

# OBSOLETO Selección Modelo ####

# funcion obsoleta
seleccion_modelo <- function(modelo, referencia){
  comparacion <- paste0("^", referencia,".diff|diff.",referencia)
  tabla <- modelo$statistics$RMSE[
    grepl(comparacion, names(modelo$statistic$RMSE))]
  nombres <- names(tabla)
  for(i in seq_along(tabla)){
    nombre <- nombres[i]
    partes <- strsplit(nombre, "\\.diff\\.")[[1]]
    modelo1 <- partes[1]
    modelo2 <- partes[2]
    cat(modelo1, "vs", modelo2, "\n")
    if(tabla[[i]]$p.value < 0.05 && tabla[[i]]$estimate < 0){
      cat(modelo1, "es estadísticamente mejor\n")
    } else if(tabla[[i]]$p.value < 0.05 && tabla[[i]]$estimate > 0){
      cat(modelo2, "es estadísticamente mejor\n")
    } else{
      cat(modelo1, "y", modelo2, "empatan estadísticamente\n")
    }
  }
}

# Comparación entre los modelos en la encuesta
top_5_encuesta <- comparacion_completa_encuesta |>
  dplyr::filter(Metodo != "Baseline") |>
  dplyr::arrange(RMSE) |>
  dplyr::slice_head(n = 5) |>
  dplyr::pull(Metodo)

modelos_top_encuesta <- lapply(
  top_5_encuesta,
  function(metodo) {
    comparacion_Dif_Encuesta[[metodo]]$algoritmo
  }
)

names(modelos_top_encuesta) <- top_5_encuesta

Com_Mod_Top_Dif_Encuesta <- caret::resamples(
  modelos_top_encuesta
)

dis_E_RMSE <- bwplot(
  Com_Mod_Top_Dif_Encuesta,
  metric = "RMSE",
  par.settings = list(
    par.xlab.text = list(cex = 1.4),
    par.ylab.text = list(cex = 1.4),
    axis.text = list(cex = 1.3)
  )
)

dis_E_RMSE

# Comparación entre los modelos en la bitacora
top_5_bitacora <- comparacion_completa_bitacora |>
  dplyr::filter(Metodo != "Baseline") |>
  dplyr::arrange(RMSE) |>
  dplyr::slice_head(n = 5) |>
  dplyr::pull(Metodo)

modelos_top_bitacora <- lapply(
  top_5_bitacora,
  function(metodo) {
    comparacion_Dif_Bitacora[[metodo]]$algoritmo
  }
)

names(modelos_top_bitacora) <- top_5_bitacora

Com_Mod_Top_Dif_Bitacora <- caret::resamples(
  modelos_top_bitacora
)

dis_B_RMSE <- bwplot(
  Com_Mod_Top_Dif_Bitacora,
  metric = "RMSE",
  par.settings = list(
    par.xlab.text = list(cex = 1.4),
    par.ylab.text = list(cex = 1.4),
    axis.text = list(cex = 1.3)
  )
)

dis_B_RMSE

save(
  dis_E_RMSE,
  dis_B_RMSE,
  file = "Datos_Selección_modelos.RData"
)
# OBSOLETO Concordancia de lin ----

datos_lin_bitacora <- tabla_descriptiva |>
  dplyr::select(
    Carga_academica_efectiva,
    Carga_Declarada_Bitacora
  ) |>
  tidyr::drop_na()

Lin_Dif_Bitacora <- DescTools::CCC(
  datos_lin_bitacora$Carga_academica_efectiva,
  datos_lin_bitacora$Carga_Declarada_Bitacora
)

datos_lin_encuesta <- tabla_descriptiva |>
  dplyr::select(
    Carga_academica_efectiva,
    Carga_Declarada_Encuesta
  ) |>
  tidyr::drop_na()

Lin_Dif_Encuesta <- DescTools::CCC(
  datos_lin_encuesta$Carga_academica_efectiva,
  datos_lin_encuesta$Carga_Declarada_Encuesta
)

Lin_mod_Dif_Encuesta <- ggplot(datos_lin_encuesta,
                               aes(Carga_academica_efectiva,
                                   Carga_Declarada_Encuesta)) +
  geom_point(alpha=.6) +
  geom_abline(
    slope = 1,
    intercept = 0,
    colour = "red",
    linetype = 2
  ) +
  labs(
    x = "Carga Estimada SCT (horas/semana)",
    y = "Carga Declarada Encuesta (horas/semana)"
  ) +
  theme_minimal()

Lin_mod_Dif_Bitacora <- ggplot(datos_lin_bitacora,
                               aes(Carga_academica_efectiva,
                                   Carga_Declarada_Bitacora)) +
  geom_point(alpha=.6) +
  geom_abline(
    slope = 1,
    intercept = 0,
    colour = "red",
    linetype = 2
  ) +
  labs(
    x = "Carga Estimada SCT (horas/semana)",
    y = "Carga Declarada Bitácora (horas/semana)"
  ) +
  theme_minimal()

save(
  Lin_Dif_Bitacora,
  Lin_Dif_Encuesta,
  Lin_mod_Dif_Encuesta,
  Lin_mod_Dif_Bitacora,
  file = "Datos_Lim.RData"
)

# OBSOLETO Modelo Mixto Dif_Encuesta ----

#' *Datos Previos* 
tabla_completa_2 <- tabla_completa_2 |>
  mutate(
    Dif_Encuesta = Carga_Declarada_Encuesta - Carga_academica_efectiva,
    Dif_Bitacora = Carga_Declarada_Bitacora - Carga_academica_efectiva
  )

tabla_completa_2$Carrera <- factor(tabla_completa_2$Carrera)
tabla_completa_2$Asignatura <- factor(tabla_completa_2$Asignatura)

# Datos Diferencias
variables <- names(tabla_completa_2)
variables <- variables[!variables %in% c("ID", "Asignatura", "Dif_Bitacora", "Carga_Declarada_Bitacora")]

variables_modelo <- c(
  "Dif_Encuesta",
  "ID",
  "Asignatura",
  variables
)

datos_modelo <- tabla_completa_2 |>
  dplyr::select(all_of(variables_modelo)) |>
  tidyr::drop_na()

#' *Solo variables aleatorias*
MME_Personal <- lmer(
  Dif_Encuesta ~
    (1|ID)+
    (1|Asignatura) +
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta,
  data = datos_modelo,
  REML = FALSE
)


#' *Agregando variables academicas*
MME_Academica <- lmer(
  Dif_Encuesta ~ 
    Nota+
    Carrera+
    Nivel+
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1|ID)+
    (1|Asignatura),
  data = datos_modelo,
  REML = FALSE
)


#' *Modelo Con todas las variables*

MME_Completo <- lmer(
  Dif_Encuesta ~
    Nota +
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Factor_Salud +
    Carrera +
    Nivel +
    Factor_Responsabilidad +
    Factor_Viaje +
    Factor_Financiamiento +
    Factor_Establecimiento_Escolar +
    (1|ID) +
    (1|Asignatura),
  data = datos_modelo,
  REML = FALSE
)

#' *Comparación*
mixto_comparacion_E <- anova(
  MME_Personal,
  MME_Academica,
  MME_Completo
)

coef_personal_encuesta <-
  crear_tabla_coeficientes(MME_Personal)

var_encuesta <- crear_tabla_varianza(MME_Personal) |>
  dplyr::mutate(
    Discrepancia = "Encuesta - SCT"
  )

icc_encuesta <- calcular_icc(MME_Personal) |>
  dplyr::mutate(
    Grupo = dplyr::recode(
      Componente,
      "Estudiante" = "ID",
      "Asignatura" = "Asignatura"
    )
  ) |>
  dplyr::select(
    Grupo,
    ICC
  )

save(
  MME_Personal,
  MME_Academica,
  MME_Completo,
  mixto_comparacion_E,
  coef_personal_encuesta,
  icc_encuesta,
  var_encuesta,
  file = "Datos_Mixto_Encuesta.RData"
)

# OBSOLETO Modelo Mixto Dif_Bitácora ----

variables <- names(tabla_completa_2)
variables <- variables[!variables %in% c( "ID", "Asignatura", "Dif_Encuesta", "Carga_Declarada_Encuesta" )]

variables_modelo <- c(
  "Dif_Bitacora",
  "ID",
  "Asignatura",
  variables
)

datos_modelo <- tabla_completa_2 |>
  dplyr::select(all_of(variables_modelo)) |>
  tidyr::drop_na()

#' *Solo variables aleatorias*
MMB_Personal <- lmer(
  Dif_Bitacora ~
    (1|ID)+
    (1|Asignatura) +
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta,
  data = datos_modelo,
  REML = FALSE
)

#' *Agregando variables academicas*
MMB_Academica <- lmer(
  Dif_Bitacora ~ 
    Nota+
    Carrera+
    Nivel+
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    (1|ID)+
    (1|Asignatura),
  data = datos_modelo,
  REML = FALSE
)

MMB_Completo <- lmer(
  Dif_Bitacora ~
    Nota +
    Carga_Percibida_Encuesta +
    Semestre_Abrumador +
    Tiempo_Insuficiente +
    Estres_percibido +
    Dificultad_Percibida_Encuesta +
    Importancia_Percibida_Encuesta +
    Motivacion_Percibida_Encuesta +
    Dedicacion_Rendimiento_Encuesta +
    Factor_Salud +
    Carrera +
    Nivel +
    Factor_Responsabilidad +
    Factor_Viaje +
    Factor_Financiamiento +
    Factor_Establecimiento_Escolar +
    (1|ID) +
    (1|Asignatura),
  data = datos_modelo,
  REML = FALSE
)


mixto_comparacion_B <- anova(
  MMB_Personal,
  MMB_Academica,
  MMB_Completo
)

coef_academica_bitacora <-
  crear_tabla_coeficientes(MMB_Academica)

coef_personal_bitacora <-
  crear_tabla_coeficientes(MMB_Personal)

var_bitacora <- crear_tabla_varianza(MMB_Personal) |>
  dplyr::mutate(
    Discrepancia = "Bitácora - SCT"
  )

icc_bitacora <- calcular_icc(MMB_Personal) |>
  dplyr::mutate(
    Grupo = dplyr::recode(
      Componente,
      "Estudiante" = "ID",
      "Asignatura" = "Asignatura"
    )
  ) |>
  dplyr::select( Grupo, ICC )

save(
  MMB_Personal,
  MMB_Academica,
  MMB_Completo,
  mixto_comparacion_B,
  coef_academica_bitacora,
  coef_personal_bitacora,
  icc_bitacora,
  var_bitacora,
  file = "Datos_Mixto_Bitacora.RData"
)

# OBSOLETO Validación Cruzada Comparación Modelos Encuesta ----

modelo_Dif_Encuesta <- tabla_Dif |>
  dplyr::select(
    -c(
      Carga_academica_efectiva,
      Carga_Declarada_Encuesta,
      Carga_Declarada_Bitacora,
      Dif_Bitacora,
      
      # Evitar fuga de información
      Horas_Totales,
      Semanas_Registradas
    )
  ) |>
  dplyr::filter(!is.na(Dif_Encuesta))

#' *Modelamiento Dif_Encuesta*

# Folds agrupados por estudiante
control_encuesta <- entrenar_modelo(modelo_Dif_Encuesta)

comparacion_Dif_Encuesta <- setNames(
  lapply(
    metodos,
    \(x) evaluar_modelo(
      modelo_Dif_Encuesta,
      "Dif_Encuesta",
      x,
      control_encuesta
    )
  ),
  metodos
)

# Las bases de la encuesta
baseline_Dif_Encuesta <- calcular_baseline( datos = modelo_Dif_Encuesta, objetivo = "Dif_Encuesta", control = control_encuesta)

rmse_baseline_encuesta <- mean( baseline_Dif_Encuesta$RMSE, na.rm = TRUE)
mae_baseline_encuesta <- mean( baseline_Dif_Encuesta$MAE, na.rm = TRUE)
rmse_sd_baseline_encuesta <- sd( baseline_Dif_Encuesta$RMSE, na.rm = TRUE)
mae_sd_baseline_encuesta <- sd( baseline_Dif_Encuesta$MAE, na.rm = TRUE)

# Construir tabla de los algoritmos
Com_Tab_Dif_Encuesta <- dplyr::bind_rows(
  lapply(
    comparacion_Dif_Encuesta,
    function(x) x$metricas
  )
)

rownames(Com_Tab_Dif_Encuesta) <- NULL

Com_Tab_Dif_Encuesta <- Com_Tab_Dif_Encuesta |>
  dplyr::mutate(
    Mejora_RMSE = 100 * (
      rmse_baseline_encuesta - RMSE
    ) / rmse_baseline_encuesta
  ) |>
  dplyr::arrange(RMSE)

# Fila de la baseline para la tabla
fila_baseline_encuesta <- data.frame(
  Metodo = "Baseline",
  RMSE = rmse_baseline_encuesta,
  RMSE_SD = rmse_sd_baseline_encuesta,
  MAE = mae_baseline_encuesta,
  MAE_SD = mae_sd_baseline_encuesta,
  
  # Por definición, la referencia
  # basada en la media tiene R2 ≈ 0
  R2 = 0,
  R2_SD = NA,
  
  Mejora_RMSE = 0
)

# Union de las tablas
Com_Tab_Dif_Encuesta_Final <- dplyr::bind_rows(
  Com_Tab_Dif_Encuesta,
  fila_baseline_encuesta
)

# OBSOLETO Validación Cruzada Comparación Modelos Bitácora ----

modelo_Dif_Bitacora <- tabla_Dif |>
  dplyr::select(
    -c(
      Carga_academica_efectiva,
      Carga_Declarada_Encuesta,
      Carga_Declarada_Bitacora,
      Dif_Encuesta,
      
      # Evitar fuga de información
      Horas_Totales,
      Semanas_Registradas
    )
  ) |>
  dplyr::filter(!is.na(Dif_Bitacora))

#' *Modelamiento Dif_Bitacora*

# Folds agrupados por estudiante
control_bitacora <- entrenar_modelo(
  modelo_Dif_Bitacora
)

comparacion_Dif_Bitacora <- setNames(
  lapply(
    metodos,
    \(x) evaluar_modelo(
      modelo_Dif_Bitacora,
      "Dif_Bitacora",
      x,
      control_bitacora
    )
  ),
  metodos
)

# Las bases de la Bitacora
baseline_Dif_Bitacora <- calcular_baseline( datos = modelo_Dif_Bitacora, objetivo = "Dif_Bitacora", control = control_bitacora)

rmse_baseline_bitacora <- mean( baseline_Dif_Bitacora$RMSE, na.rm = TRUE)
mae_baseline_bitacora <- mean( baseline_Dif_Bitacora$MAE, na.rm = TRUE)
rmse_sd_baseline_bitacora <- sd( baseline_Dif_Bitacora$RMSE, na.rm = TRUE)
mae_sd_baseline_bitacora <- sd( baseline_Dif_Bitacora$MAE, na.rm = TRUE)
r2_baseline_bitacora <- mean( baseline_Dif_Bitacora$R2, na.rm = TRUE)
r2_sd_baseline_bitacora <- sd( baseline_Dif_Bitacora$R2, na.rm = TRUE)

# Construir tabla de los algoritmos
Com_Tab_Dif_Bitacora <- do.call(
  rbind,
  lapply(
    comparacion_Dif_Bitacora,
    \(x) x$metricas
  )
)
rownames(Com_Tab_Dif_Bitacora) <- NULL

Com_Tab_Dif_Bitacora <- Com_Tab_Dif_Bitacora |>
  dplyr::mutate(
    Mejora_RMSE = 100 * (
      rmse_baseline_bitacora - RMSE
    ) / rmse_baseline_bitacora
  ) |>
  dplyr::arrange(RMSE)

# Fila de la baseline para la tabla
fila_baseline_bitacora <- data.frame(
  Metodo = "Baseline",
  RMSE = rmse_baseline_bitacora,
  RMSE_SD = rmse_sd_baseline_bitacora,
  MAE = mae_baseline_bitacora,
  MAE_SD = mae_sd_baseline_bitacora,
  
  # Por definición, la referencia
  # basada en la media tiene R2 ≈ 0
  R2 = r2_baseline_bitacora,
  R2_SD = r2_sd_baseline_bitacora,
  
  Mejora_RMSE = 0
)

# Union de las tablas
Com_Tab_Dif_Bitacora_Final <- dplyr::bind_rows(
  Com_Tab_Dif_Bitacora,
  fila_baseline_bitacora
)

# Código no utilizado ----

# Revisar la silueta
sil_k4 <- silhouette(
  pam_encuesta_4,
  dist(datos_cluster_encuesta)
)

sli_com_k4 <- aggregate(
  sil_k4[, "sil_width"],
  by = list(Cluster = sil_k4[, "cluster"]),
  FUN = mean
)

grafico_sil_enc_4 <- plot(
  sil_k4,
  main = "silueta - Encuesta"
)

sil_k6 <- silhouette(
  pam_encuesta_6,
  dist(datos_cluster_encuesta)
)

sli_com_k6 <- aggregate(
  sil_k6[, "sil_width"],
  by = list(Cluster = sil_k6[, "cluster"]),
  FUN = mean
)

grafico_sil_enc_6 <- plot(
  sil_k4,
  main = "silueta - Encuesta"
)

# Generación de modelos proporcionales con los estudiantes

modelo_proporcional_encuesta <- lmer(
  Diferencia ~ Promedio + (1 | ID),
  data = datos_encuesta,
  REML = FALSE
)

modelo_proporcional_bitacora <- lmer(
  Diferencia ~ Promedio + (1 | ID),
  data = datos_bitacora,
  REML = FALSE
)

coef_encuesta <- summary(modelo_proporcional_encuesta)$coefficients
coef_bitacora <- summary(modelo_proporcional_bitacora)$coefficients

# Intervalo de confianza
ic_encuesta <- confint(
  modelo_proporcional_encuesta,
  parm = "Promedio",
  method = "Wald"
)

ic_bitacora <- confint(
  modelo_proporcional_bitacora,
  parm = "Promedio",
  method = "Wald"
)

#' * Modelos de las distintas cargas académicas, sin las asignaturas*
modelo_nota <- tabla_completa %>% select( !c( "Carga_academica_efectiva", "TEL", "Carga_Declarada_Encuesta", "Carga_Declarada_Bitacora", "Carga_Percibida_Encuesta" ), -starts_with("Asignatura"))
modelo_Declarada_E <- tabla_completa %>% select( !c( "Carga_academica_efectiva", "TEL", "Nota", "Carga_Declarada_Bitacora", "Carga_Percibida_Encuesta"), -starts_with("Asignatura"))
modelo_Declarada_B <- tabla_completa %>% select( !c( "Carga_academica_efectiva", "TEL", "Nota", "Carga_Declarada_Encuesta", "Carga_Percibida_Encuesta"), -starts_with("Asignatura"))
modelo_Efectiva <- tabla_completa %>% select( !c("Carga_Declarada_Bitacora", "TEL", "Nota", "Carga_Declarada_Encuesta", "Carga_Percibida_Encuesta"), -starts_with("Asignatura"))
modelo_Percibida <- tabla_completa %>% select( !c( "Carga_Declarada_Bitacora", "TEL", "Nota", "Carga_Declarada_Encuesta", "Carga_academica_efectiva"), -starts_with("Asignatura"))


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' *Revisión de los sesgos*
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


resultados_fisher <- lapply(
  variables_categoricas,
  function(variable) {
    
    tabla <- table(
      sesgo_estudiantes[[variable]],
      sesgo_estudiantes$RespondioBitacora
    )
    
    prueba <- fisher.test(
      tabla,
      simulate.p.value = TRUE,
      B = 100000
    )
    
    data.frame(
      Variable = variable,
      P_value = prueba$p.value
    )
  }
) |>
  dplyr::bind_rows()

resultados_wilcox <- lapply(
  variables_ordinales,
  function(variable) {
    
    prueba <- wilcox.test(
      sesgo_estudiantes[[variable]] ~
        sesgo_estudiantes$RespondioBitacora
    )
    
    data.frame(
      Variable = variable,
      P_value = prueba$p.value
    )
  }
) |>
  dplyr::bind_rows()

resultados_sesgo <- bind_rows(
  resultados_fisher |> mutate(Prueba = "Fisher"),
  resultados_wilcox |> mutate(Prueba = "Wilcoxon")
) |>
  mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )

resultados_sesgo <- resultados_sesgo|>
  select(
    "Variable",
    "Prueba",
    "P_value",
    "P_ajustado"
  )

nombres_sesgo <- names(sesgo_estudiantes)

#'*Eliminar los datos NA*
# Debido a que los algoritmos no puedes calcular la probabilidad de predicir un dato inexitente
# hay que eliminarlo preantivamente

modelo_nota <- modelo_nota |>
  dplyr::filter(!is.na(Nota))
# Hay 10 Notas que son NA

modelo_Efectiva <- modelo_Efectiva |>
  dplyr::filter(!is.na(Carga_academica_efectiva))
# hay 1 Carga académica efectiva que son NA

modelo_Declarada_E <- modelo_Declarada_E |>
  dplyr::filter(!is.na(Carga_Declarada_Encuesta))
# hay 0 Carga académica declarada en la encuesta que son NA

modelo_Declarada_B <- modelo_Declarada_B |>
  dplyr::filter(!is.na(Carga_Declarada_Bitacora))
# hay 65 Carga académica declara en la bitácora que son NA

modelo_Percibida <- modelo_Percibida |>
  dplyr::filter(!is.na(Carga_Percibida_Encuesta))
# Hay 1 Carga académica percibida que son NA

# Se puede notar que las filas eliminadas de la mayoria de los modelos son leves
# pero queda claro que hay una exclución la carga academica declarada bitacora
# hay que comprobar que no se tiene sesgo debido a la eliminación

#' * Modelo con asignaturas asociadas a las notas *
# En caso de ser necesario compararlos con los de sin asignaturas
M_Nota_Asignatura <- tabla_completa |>
  select(
    !c( "Carga_academica_efectiva", "TEL", "Carga_Declarada_Encuesta", "Carga_Declarada_Bitacora", "Carga_Percibida_Encuesta" )
  )
M_DeclaradaE_Asignatura <- tabla_completa |>
  select(
    !c( "Carga_academica_efectiva", "TEL", "Nota", "Carga_Declarada_Bitacora", "Carga_Percibida_Encuesta")
  )
M_DeclaradaB_Asignatura <- tabla_completa |>
  select(
    !c( "Carga_academica_efectiva", "TEL", "Nota", "Carga_Declarada_Encuesta", "Carga_Percibida_Encuesta")
  )

#Si bien se genero el modelo de efectiva con asignatura, no se realizara un análisis
M_Efectiva_Asignatura <- tabla_completa |>
  select(
    !c("Carga_Declarada_Bitacora", "TEL", "Nota", "Carga_Declarada_Encuesta", "Carga_Percibida_Encuesta")
  )

M_percibida_Asignatura <- tabla_completa |>
  select(
    !c( "Carga_Declarada_Bitacora", "TEL", "Nota", "Carga_Declarada_Encuesta", "Carga_academica_efectiva")
  )

# Caracterización

#caractirización de los datos en escalas
caracterización <- c()

tabla_prueba <- tabla_factores %>%
  count(Semestre_Abrumador) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Semestre_abrumador"]] <- tabla_prueba

tabla_prueba <- tabla_factores %>%
  count(Tiempo_Insuficiente) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Tiempo_Insuficiente"]] <- tabla_prueba

tabla_prueba <- tabla_factores %>%
  count(Estres_percibido) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Estres_Percibido"]] <- tabla_prueba


tabla_prueba <- tabla_factores %>%
  count(Factor_Responsabilidad) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Factor_Responsabilidad"]] <- tabla_prueba

tabla_prueba <- tabla_factores %>%
  count(Factor_Viaje) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Factor_Viaje"]] <- tabla_prueba

tabla_prueba <- tabla_factores %>%
  count(Factor_Salud) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Factor_Salud"]] <- tabla_prueba

tabla_prueba <- tabla_factores %>%
  count(Factor_Establecimiento_Escolar) %>%
  mutate(porcentaje = n/sum(n)*100)
caracterización[["C_Factor_Establecimiento_Escolar"]] <- tabla_prueba

#Caracterización de las variables numericas de las tablas (Declara, efectiva, notas)
variables <- data.frame(
  Categoria = character(),
  Media = numeric(),
  Mediana = numeric(),
  SD = numeric(),
  Min = numeric(),
  Max = numeric()
)

tabla_prueba <- tabla_descriptiva_factor %>%
  summarise(
    Categoria = "Nota",
    Media = mean(Nota, na.rm = TRUE),
    Mediana = median(Nota, na.rm = TRUE),
    SD = sd(Nota, na.rm = TRUE),
    Min = min(Nota, na.rm = TRUE),
    Max = max(Nota, na.rm = TRUE)
  )
variables <- bind_rows(variables, tabla_prueba)

tabla_prueba <- tabla_descriptiva_factor %>%
  summarise(
    Categoria = "Carga_academica_efectiva",
    Media = mean(Carga_academica_efectiva, na.rm = TRUE),
    Mediana = median(Carga_academica_efectiva, na.rm = TRUE),
    SD = sd(Carga_academica_efectiva, na.rm = TRUE),
    Min = min(Carga_academica_efectiva, na.rm = TRUE),
    Max = max(Carga_academica_efectiva, na.rm = TRUE)
  )
variables <- bind_rows(variables, tabla_prueba)

tabla_prueba <- tabla_descriptiva_factor %>%
  summarise(
    Categoria = "Carga_Declarada_Encuesta",
    Media = mean(Carga_Declarada_Encuesta, na.rm = TRUE),
    Mediana = median(Carga_Declarada_Encuesta, na.rm = TRUE),
    SD = sd(Carga_Declarada_Encuesta, na.rm = TRUE),
    Min = min(Carga_Declarada_Encuesta, na.rm = TRUE),
    Max = max(Carga_Declarada_Encuesta, na.rm = TRUE)
  )
variables <- bind_rows(variables, tabla_prueba)

tabla_prueba <- tabla_descriptiva_factor %>%
  summarise(
    Categoria = "Carga_Declarada_Bitacora",
    Media = mean(Carga_Declarada_Bitacora, na.rm = TRUE),
    Mediana = median(Carga_Declarada_Bitacora, na.rm = TRUE),
    SD = sd(Carga_Declarada_Bitacora, na.rm = TRUE),
    Min = min(Carga_Declarada_Bitacora, na.rm = TRUE),
    Max = max(Carga_Declarada_Bitacora, na.rm = TRUE)
  )
variables <- bind_rows(variables, tabla_prueba)


#Caracterización de las asignaturas y carrera

Ca_Asignatura <- tabla_descriptiva_factor %>%
  group_by(Asignatura) %>%
  summarise(
    Nota = mean(Nota, na.rm = TRUE),
    Carga_Declarada_Encuesta = mean(Carga_Declarada_Encuesta, na.rm = TRUE),
    Carga_Declarada_Bitacora = mean(Carga_Declarada_Bitacora, na.rm = TRUE),
    Carga_Academica_Efectiva = mean(Carga_academica_efectiva, na.rm = TRUE)
  )

Ca_Carrera <- tabla_descriptiva_factor %>%
  group_by(Carrera) %>%
  summarise(
    Nota = mean(Nota, na.rm = TRUE),
    Carga_Declarada_Encuesta = mean(Carga_Declarada_Encuesta, na.rm = TRUE),
    Carga_Declarada_Bitacora = mean(Carga_Declarada_Bitacora, na.rm = TRUE),
    Carga_Academica_Efectiva = mean(Carga_academica_efectiva, na.rm = TRUE)
  )
#matrices de correlacion bonita
#CUATRO VARIABLES
#por las tres tipo de correlaciones

#rpubs, hacer las matrices globales, despues por la carrera
#al subirlas, indicar como se mide, y de donde viene.


#' *Cambio de codigo*



#' *Resumen de los cluster*

# Resumen de los datos de los cluster de la encuesta
resumen_cluster_encuesta <- cluster_encuesta |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    # Media_Dif = mean(Dif_Encuesta_Media),
    # Mediana_Dif = median(Dif_Encuesta_Media),
    SD_Dif = mean(Dif_Encuesta_SD),
    .groups = "drop"
  )

# Resumen de los datos de los cluster de la bitacora


resumen_cluster_encuesta
resumen_cluster_bitacora

#' *Caracterización de los estudiantes*

# Datos relacionados a las asignaturas
variables_asignatura <- tabla_completa_2 |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    Nota = mean(Nota, na.rm = TRUE),
    
    Carga_Percibida =
      mean(Carga_Percibida_Encuesta, na.rm = TRUE),
    
    Dificultad =
      mean(Dificultad_Percibida_Encuesta, na.rm = TRUE),
    
    Importancia =
      mean(Importancia_Percibida_Encuesta, na.rm = TRUE),
    
    Motivacion =
      mean(Motivacion_Percibida_Encuesta, na.rm = TRUE),
    
    Dedicacion_Rendimiento =
      mean(Dedicacion_Rendimiento_Encuesta, na.rm = TRUE),
    
    .groups = "drop"
  )

# Datos relacionados a los estudiantes
variables_estudiante <- tabla_completa_2 |>
  dplyr::group_by(ID) |>
  dplyr::summarise(
    Carrera = dplyr::first(Carrera),
    Nivel = dplyr::first(Nivel),
    
    Semestre_Abrumador =
      dplyr::first(Semestre_Abrumador),
    
    Tiempo_Insuficiente =
      dplyr::first(Tiempo_Insuficiente),
    
    Estres_percibido =
      dplyr::first(Estres_percibido),
    
    Factor_Salud =
      dplyr::first(Factor_Salud),
    
    Factor_Responsabilidad =
      dplyr::first(Factor_Responsabilidad),
    
    Factor_Viaje =
      dplyr::first(Factor_Viaje),
    
    Factor_Financiamiento =
      dplyr::first(Factor_Financiamiento),
    
    Factor_Establecimiento_Escolar =
      dplyr::first(Factor_Establecimiento_Escolar),
    
    .groups = "drop"
  )

# Unificación de los datos
caracteristicas_estudiantes <- variables_asignatura |>
  dplyr::left_join(
    variables_estudiante,
    by = "ID"
  )

#'*Asociarlas a los clusters*

#Encuesta
datos_cluster_encuesta_caracteristicas <- cluster_encuesta |>
  dplyr::select(ID, Cluster) |>
  dplyr::left_join(
    caracteristicas_estudiantes,
    by = "ID"
  )

#Bitácora


#' *Resumen de las caracterizaciones de los cluster*

# Resumen de la encuesta
resumen_caracteristicas_encuesta <-
  datos_cluster_encuesta_caracteristicas |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    Nota = 
      mean(Nota, na.rm = TRUE),
    Carga_Percibida = 
      mean(Carga_Percibida, na.rm = TRUE),
    Dificultad = 
      mean(Dificultad, na.rm = TRUE),
    Importancia = 
      mean(Importancia, na.rm = TRUE),
    Motivacion = 
      mean(Motivacion, na.rm = TRUE),
    Dedicacion_Rendimiento = 
      mean(Dedicacion_Rendimiento, na.rm = TRUE),
    Estres_percibido = 
      mean(Estres_percibido, na.rm = TRUE),
    Tiempo_Insuficiente =
      mean(Tiempo_Insuficiente, na.rm = TRUE),
    Semestre_Abrumador =
      mean(Semestre_Abrumador, na.rm = TRUE),
    .groups = "drop"
  )

# Resumen de la bitacora


#' *Pruebas utilizando Wilcox-Test*

# Pruebas de los datos ordinales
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

pruebas_cluster <- function(datos, variables) {
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      formula <- as.formula(
        paste(variable, "~ Cluster")
      )
      
      prueba <- wilcox.test(
        formula,
        data = datos,
        exact = FALSE
      )
      
      data.frame(
        Variable = variable,
        W = unname(prueba$statistic),
        P_value = prueba$p.value
      )
    }
  )
  
  dplyr::bind_rows(resultados)
}

# Comprobando en la encuesta
pruebas_encuesta <- pruebas_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_comparar
)



#Agregar P-Ajustado
# Encuesta
pruebas_encuesta <- pruebas_encuesta |>
  dplyr::mutate(
    P_ajustado = p.adjust(
      P_value,
      method = "BH"
    )
  )



pruebas_encuesta
pruebas_bitacora


# Prueba de los datos categoricos
set.seed(10403)

variables_categoricas <- c(
  "Factor_Salud",
  "Factor_Responsabilidad",
  "Factor_Viaje",
  "Factor_Financiamiento",
  "Factor_Establecimiento_Escolar",
  "Carrera",
  "Nivel"
)

pruebas_categoricas_cluster <- function(datos, variables) {
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      tabla <- table(
        datos[[variable]],
        datos$Cluster
      )
      
      prueba <- fisher.test(
        tabla,
        simulate.p.value = TRUE,
        B = 10000
      )
      
      data.frame(
        Variable = variable,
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

# Encuesta
categoricas_encuesta <- pruebas_categoricas_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_categoricas
)



categoricas_encuesta
categoricas_bitacora


#' *Distribución de la carrera y niveles*

# Distrubución de las carreras de los estudiantes
# Encuesta
tabla_carrera_encuesta <- table(
  datos_cluster_encuesta_caracteristicas$Carrera,
  datos_cluster_encuesta_caracteristicas$Cluster
)


# Distribución de los niveles de los estudiantes
# Encuesta
tabla_nivel_encuesta <- table(
  datos_cluster_encuesta_caracteristicas$Nivel,
  datos_cluster_encuesta_caracteristicas$Cluster
)


tabla_carrera_encuesta
tabla_carrera_bitacora
tabla_nivel_encuesta
tabla_nivel_bitacora


# Distribución dentro de cada carrera
dist_carrera_encuesta <- prop.table(
  tabla_carrera_encuesta,
  margin = 1
)



dist_nivel_encuesta <- prop.table(
  tabla_nivel_encuesta,
  margin = 1
)



dist_carrera_encuesta
dist_carrera_bitacora
dist_nivel_encuesta
dist_nivel_bitacora

#' *Relación Carrera-Nivel de las cargas*

# Distribución relación carrera-nivel de Encuesta
carr_niv_encuesta <- table(
  datos_cluster_encuesta_caracteristicas$Carrera,
  datos_cluster_encuesta_caracteristicas$Nivel
)

car_niv_dist_encuesta <- prop.table(
  table(
    datos_cluster_encuesta_caracteristicas$Carrera,
    datos_cluster_encuesta_caracteristicas$Nivel
  ),
  margin = 1
)

# Distribución relación carrera-nivel de Bitácora


carr_niv_encuesta
car_niv_dist_encuesta
carr_niv_bitacora
car_niv_dist_bitacora


#' *V de Cramér*

# Debido a que carrera ing ejec en minas no se encuentran

v_cramer_car_encuesta <- CramerV(tabla_carrera_encuesta)

v_cramer_niv_encuesta <- CramerV(tabla_nivel_encuesta)


v_cramer_car_encuesta
v_cramer_car_bitacora
v_cramer_niv_encuesta
v_cramer_niv_bitacora

# Cuantificar la relación
tabla_carrera_nivel_encuesta <- table(
  factor(datos_cluster_encuesta_caracteristicas$Carrera),
  factor(datos_cluster_encuesta_caracteristicas$Nivel)
)




v_cramer_car_niv_encuesta <- CramerV(tabla_carrera_nivel_encuesta)


v_cramer_car_niv_encuesta
v_cramer_car_niv_bitacora

#' *Tamaño de los efectos*

efectos_cluster <- function(datos, variables) {
  
  resultados <- lapply(
    variables,
    function(variable) {
      
      formula <- as.formula(
        paste(variable, "~ Cluster")
      )
      
      efecto <- effectsize::rank_biserial(
        formula,
        data = datos
      )
      
      data.frame(
        Variable = variable,
        Efecto = efecto$r_rank_biserial,
        IC_Inferior = efecto$CI_low,
        IC_Superior = efecto$CI_high
      )
    }
  )
  
  dplyr::bind_rows(resultados)
}

efectos_encuesta <- efectos_cluster(
  datos_cluster_encuesta_caracteristicas,
  variables_comparar
)



efectos_encuesta
efectos_bitacora

# Revisar si los estudiante de diferentes cluster, 
# estan expuesto a asignaturas diferentes y se esas presentan discrepancias mayores

detalle_cluster_encuesta <- tabla_completa_2 |>
  dplyr::select(
    ID,
    Carrera,
    Nivel,
    Asignatura,
    Dif_Encuesta
  ) |>
  dplyr::left_join(
    cluster_encuesta |>
      dplyr::select(ID, Cluster_2),
    by = "ID"
  ) |>
  dplyr::rename(
    Cluster = Cluster_2
  ) |>
  dplyr::filter(
    !is.na(Dif_Encuesta),
    !is.na(Cluster)
  )



# Que Asignaturas pertenecen a cada cluster

asignaturas_cluster_encuesta <- detalle_cluster_encuesta |>
  dplyr::count(
    Asignatura,
    Cluster,
    name = "N"
  ) |>
  tidyr::pivot_wider(
    names_from = Cluster,
    values_from = N,
    values_fill = 0,
    names_prefix = "Cluster_"
  )



asignaturas_cluster_encuesta
asignaturas_cluster_bitacora

# Resumen de cada asignatura en los cluster y su discrepancia en cada una de las bases de datos
resumen_asignaturas_encuesta <- detalle_cluster_encuesta |>
  dplyr::group_by(
    Asignatura,
    Cluster
  ) |>
  dplyr::summarise(
    N = dplyr::n(),
    Media_Dif = mean(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    Mediana_Dif = median(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    SD_Dif = sd(
      Dif_Encuesta,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    dplyr::desc(abs(Media_Dif))
  )



print(
  resumen_asignaturas_encuesta,
  n = Inf
)

print(
  resumen_asignaturas_bitacora,
  n = Inf
)


# Revisar sin separa los cluster


print(
  resumen_general_asignaturas_encuesta,
  n = Inf
)

print(
  resumen_general_asignaturas_bitacora,
  n = Inf
)

# Se muestra que hay una señar que no puede indicar que la asignatura tiene algo que ver

asignatura_cluster_encuesta <- detalle_cluster_encuesta |>
  dplyr::group_by(Asignatura, Cluster) |>
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    Media_Dif = mean(Dif_Encuesta, na.rm = TRUE),
    Mediana_Dif = median(Dif_Encuesta, na.rm = TRUE),
    SD_Dif = sd(Dif_Encuesta, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    Asignatura,
    Cluster
  )

proporcion_asignatura_cluster <- detalle_cluster_encuesta |>
  dplyr::distinct(
    ID,
    Asignatura,
    Cluster
  ) |>
  dplyr::count(
    Asignatura,
    Cluster,
    name = "N"
  ) |>
  dplyr::group_by(Asignatura) |>
  dplyr::mutate(
    Total = sum(N),
    Proporcion = N / Total
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    dplyr::desc(Total),
    Asignatura,
    Cluster
  )



#Primera de la seccion
print(asignatura_cluster_encuesta, n = Inf)

print(asignatura_cluster_bitacora, n = Inf)

#Segunda de la seccion
print(proporcion_asignatura_cluster, n = Inf)


#' *Concentración encuesta*
concentracion_estudiante <- detalle_cluster_encuesta |>
  dplyr::group_by(ID, Cluster) |>
  dplyr::summarise(
    
    N_Asignaturas = dplyr::n(),
    
    Media_Dif = mean(Dif_Encuesta,na.rm = TRUE),
    
    SD_Dif = sd( Dif_Encuesta, na.rm = TRUE),
    
    Max_Dif = max( Dif_Encuesta, na.rm = TRUE),
    
    Min_Dif = min( Dif_Encuesta, na.rm = TRUE),
    
    # Mayor discrepancia absoluta
    Max_Absoluta = max( abs(Dif_Encuesta), na.rm = TRUE),
    
    # Promedio de discrepancia absoluta
    Media_Absoluta = mean( abs(Dif_Encuesta), na.rm = TRUE),
    
    # Proporción de asignaturas sobre SCT
    Prop_Positivas = mean( Dif_Encuesta > 0, na.rm = TRUE),
    
    .groups = "drop"
  )

resumen_concentracion_encuesta <- concentracion_estudiante |>
  dplyr::group_by(Cluster) |>
  dplyr::summarise(
    N = dplyr::n(),
    
    Media_Max_Absoluta =
      mean(Max_Absoluta, na.rm = TRUE),
    
    Mediana_Max_Absoluta =
      median(Max_Absoluta, na.rm = TRUE),
    
    Media_Absoluta =
      mean(Media_Absoluta, na.rm = TRUE),
    
    Media_SD =
      mean(SD_Dif, na.rm = TRUE),
    
    Media_Prop_Positivas =
      mean(Prop_Positivas, na.rm = TRUE),
    
    .groups = "drop"
  )



resumen_concentracion_encuesta
resumen_concentracion_bitacora



# Asignatura extrema



print(asignatura_extrema, n = Inf)



print(asignaturas_extremas_cluster, n = Inf)


pam_encuesta <- pam(
  datos_cluster_encuesta,
  k = 4
)

cluster_encuesta$Cluster <- 
  factor(pam_encuesta$clustering)

pam_bitacora <- pam(
  datos_cluster_bitacora,
  k = 2
)

cluster_bitacora$Cluster <-
  factor(pam_bitacora$clustering)

tabla_dist_encuesta_4 <- table(cluster_encuesta$Cluster)
# 1  2  3  4 
#18 12 13  4 

tabla_dist_bitacora <- table(cluster_bitacora$Cluster)
# 1  2 
#21 16

# Grafica de silueta

#Encuesta
sil_encuesta <- silhouette(
  pam_encuesta$clustering,
  dist(datos_cluster_encuesta))
summary(sil_encuesta)



#Bitácora
sil_bitacora <- silhouette(
  pam_bitacora$clustering,
  dist(datos_cluster_bitacora))
summary(sil_bitacora)

plot(
  sil_bitacora,
  main = "Silueta - Bitácora"
)

#' *Gráfico de Discrepancia de la Encuesta*

# Encuesta K = 4
graf_dis_encuesta_4 <- ggplot(
  cluster_encuesta,
  aes(
    x = Dif_Encuesta_Media,
    y = Dif_Encuesta_SD,
    color = Cluster
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  labs(
    title = "Clusters de discrepancia de la encuesta (K = 4)",
    x = "Discrepancia media (horas/semana)",
    y = "Variabilidad de la discrepancia"
  ) +
  theme_minimal()

# Bitácora K = 2
graf_dis_bitacora <- ggplot(
  cluster_bitacora,
  aes(
    x = Dif_Bitacora_Media,
    y = Dif_Bitacora_SD,
    color = Cluster
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  labs(
    title = "Clusters de discrepancia de la bitacora",
    x = "Discrepancia media (horas/semana)",
    y = "Variabilidad de la discrepancia"
  ) +
  theme_minimal()

graf_dis_encuesta_4
graf_dis_bitacora

# Verificación de los datos de la Bitacora

set.seed(10403)

cluster_bitacora |>
  dplyr::arrange(
    dplyr::desc(Dif_Bitacora_SD)
  ) |>
  dplyr::select(
    ID,
    Dif_Bitacora_Media,
    Dif_Bitacora_SD,
    Cluster
  ) |>
  head(10)

# Encuesta K = 2

pam_encuesta_2 <- pam(
  datos_cluster_encuesta,
  k = 2
)

cluster_encuesta$Cluster_2 <-
  factor(pam_encuesta_2$clustering)

tabla_dist_encuesta_2 <- table(cluster_encuesta$Cluster_2)

graf_dis_encuesta <- ggplot(
  cluster_encuesta,
  aes(
    x = Dif_Encuesta_Media,
    y = Dif_Encuesta_SD,
    color = Cluster_2
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  labs(
    title = "Clusters de discrepancia de la encuesta (K = 2)",
    x = "Discrepancia media (horas/semana)",
    y = "Variabilidad de la discrepancia"
  ) +
  theme_minimal()

#' *Caso curioso*
# Los casos de estos estudiantes, nos muestra que ellos declararon mucho más de lo que es estimado
# Especifico teoría de computación que entrega valores muchos más altos que los demás
# muestra valores altos +18.3, +21, +19.3 y +36.7 en distintos estudiantes.

cluster_caso_curioso <- tabla_completa_2 |>
  dplyr::filter(
    ID %in% c(
      "ICIEC1137",
      "ICIEC1113",
      "ICIEC1125",
      "ICIEC1131",
      "ICBBI1129"
    )
  ) |>
  dplyr::select(
    ID,
    Asignatura,
    Carga_academica_efectiva,
    Carga_Declarada_Bitacora,
    Dif_Bitacora
  ) |>
  dplyr::arrange(ID, dplyr::desc(Dif_Bitacora))


#' *Cluster Finales de Encuesta y Bitacora*

set.seed(10403)

# Encuesta k = 2
# Muestra mejores resultados y tiene mejor distribución que el de K = 4

pam_encuesta <- cluster::pam(
  datos_cluster_encuesta,
  k = 2
)

cluster_encuesta$Cluster <-
  factor(pam_encuesta$clustering)

# Bitácora K = 2
# Nos da los mejores resultados en comparación de los demás valores


# Silueta
# Silueta del encuesta
sil_encuesta <- cluster::silhouette(
  pam_encuesta$clustering,
  dist(datos_cluster_encuesta)
)

# Silueta del bitacora





#' *Dif_Encuesta*

seleccion_modelo(Com_Mod_Diff_Dif_Encuesta , "ranger")
seleccion_modelo(Com_Mod_Diff_Dif_Encuesta , "rf")
seleccion_modelo(Com_Mod_Diff_Dif_Encuesta , "pls")
seleccion_modelo(Com_Mod_Diff_Dif_Encuesta , "glmnet")
seleccion_modelo(Com_Mod_Diff_Dif_Encuesta , "gbm")

#Nos queda que la mejor entre las 5 es ranger, debido a que son mayoritariamente similares y la que destaca es ranger

#' *Dif_Bitacora*

seleccion_modelo(Com_Mod_Diff_Dif_Bitacora , "ranger")
seleccion_modelo(Com_Mod_Diff_Dif_Bitacora , "rf")
seleccion_modelo(Com_Mod_Diff_Dif_Bitacora , "glmnet")
seleccion_modelo(Com_Mod_Diff_Dif_Bitacora , "svmRadial")
seleccion_modelo(Com_Mod_Diff_Dif_Bitacora , "pls")


#' #' *Comparación entre los modelos*
#' Comparacion_Encuesta <- resamples(
#'   list(
#'     lm        = comparacion_Dif_Encuesta$lm$algoritmo,
#'     glmnet    = comparacion_Dif_Encuesta$glmnet$algoritmo,
#'     rpart     = comparacion_Dif_Encuesta$rpart$algoritmo,
#'     rf        = comparacion_Dif_Encuesta$rf$algoritmo,
#'     svmRadial = comparacion_Dif_Encuesta$svmRadial$algoritmo,
#'     ridge     = comparacion_Dif_Encuesta$ridge$algoritmo,
#'     pls       = comparacion_Dif_Encuesta$pls$algoritmo,
#'     pcr       = comparacion_Dif_Encuesta$pcr$algoritmo,
#'     knn       = comparacion_Dif_Encuesta$knn$algoritmo,
#'     ranger    = comparacion_Dif_Encuesta$ranger$algoritmo,
#'     gbm       = comparacion_Dif_Encuesta$gbm$algoritmo,
#'     cubist    = comparacion_Dif_Encuesta$cubist$algoritmo,
#'     earth     = comparacion_Dif_Encuesta$earth$algoritmo
#'   )
#' )
#' 
#' Comparacion_Bitacora <- resamples(
#'   list(
#'     lm        = comparacion_Dif_Bitacora$lm$algoritmo,
#'     glmnet    = comparacion_Dif_Bitacora$glmnet$algoritmo,
#'     rpart     = comparacion_Dif_Bitacora$rpart$algoritmo,
#'     rf        = comparacion_Dif_Bitacora$rf$algoritmo,
#'     svmRadial = comparacion_Dif_Bitacora$svmRadial$algoritmo,
#'     ridge     = comparacion_Dif_Bitacora$ridge$algoritmo,
#'     pls       = comparacion_Dif_Bitacora$pls$algoritmo,
#'     pcr       = comparacion_Dif_Bitacora$pcr$algoritmo,
#'     knn       = comparacion_Dif_Bitacora$knn$algoritmo,
#'     ranger    = comparacion_Dif_Bitacora$ranger$algoritmo,
#'     gbm       = comparacion_Dif_Bitacora$gbm$algoritmo,
#'     cubist    = comparacion_Dif_Bitacora$cubist$algoritmo,
#'     earth     = comparacion_Dif_Bitacora$earth$algoritmo
#'   )
#' )
#' 
#' dis_E_RMSE <- bwplot(
#'   Comparacion_Encuesta,
#'   metric = "RMSE"
#' )
#' 
#' dis_E_R2 <- bwplot(
#'   Comparacion_Encuesta,
#'   metric = "Rsquared"
#' )
#' 
#' dis_B_RMSE <- bwplot(
#'   Comparacion_Bitacora,
#'   metric = "RMSE"
#' )
#' 
#' dis_B_R2 <- bwplot(
#'   Comparacion_Bitacora,
#'   metric = "Rsquared"
#' )

# # Antiguo
# control <- entrenar_modelo(modelo_Dif_Encuesta)
# comparacion_Dif_Encuesta <- c(
#   list(baseline = baseline_modelo(modelo_Dif_Encuesta, "Dif_Encuesta")),
#   setNames(lapply(metodos, \(x) evaluar_modelo(modelo_Dif_Encuesta, "Dif_Encuesta", x, control)), metodos))
# 
# Com_Tab_Dif_Encuesta <- do.call(
#   rbind,
#   lapply(comparacion_Dif_Encuesta, \(x) x$metricas))
# 
# rownames(Com_Tab_Dif_Encuesta) <- NULL
# 
# top_modelos <- Com_Tab_Dif_Encuesta |>
#   dplyr::arrange(RMSE) |>
#   dplyr::slice(1:5)
# 
# modelos <- Filter(
#   \(x) !is.null(x$algoritmo),
#   comparacion_Dif_Encuesta[-1])
# 
# modelos_train <- setNames(
#   lapply(modelos, \(x) x$algoritmo),
#   sapply(modelos, \(x) x$metodo))
# 
# Com_Mod_Dif_Encuesta <- resamples(modelos_train)
# summary(Com_Mod_Dif_Encuesta)
# bwplot(Com_Mod_Dif_Encuesta)
# 
# modelos_top <- modelos_train[top_modelos[["Metodo"]]]
# Com_Mod_Top_Dif_Encuesta <- resamples(modelos_top)
# Com_Mod_Diff_Dif_Encuesta <- diff(Com_Mod_Top_Dif_Encuesta)
# summary(Com_Mod_Diff_Dif_Encuesta)



#' #' *Modelamiento Dif_Bitacora*
#' control <- entrenar_modelo(modelo_Dif_Bitacora)
#' comparacion_Dif_Bitacora <- c(
#'   list(baseline = baseline_modelo(modelo_Dif_Bitacora, "Dif_Bitacora")),
#'   setNames(lapply(metodos, \(x) evaluar_modelo(modelo_Dif_Bitacora, "Dif_Bitacora", x, control)), metodos))
#' 
#' Com_Tab_Dif_Bitacora <- do.call(
#'   rbind,
#'   lapply(comparacion_Dif_Bitacora, \(x) x$metricas))
#' 
#' rownames(Com_Tab_Dif_Bitacora) <- NULL
#' 
#' top_modelos <- Com_Tab_Dif_Bitacora |>
#'   dplyr::arrange(RMSE) |>
#'   dplyr::slice(1:5)
#' 
#' modelos <- Filter(
#'   \(x) !is.null(x$algoritmo),
#'   comparacion_Dif_Bitacora[-1])
#' 
#' modelos_train <- setNames(
#'   lapply(modelos, \(x) x$algoritmo),
#'   sapply(modelos, \(x) x$metodo))
#' 
#' Com_Mod_Dif_Bitacora <- resamples(modelos_train)
#' summary(Com_Mod_Dif_Bitacora)
#' bwplot(Com_Mod_Dif_Bitacora)
#' 
#' modelos_top <- modelos_train[top_modelos[["Metodo"]]]
#' Com_Mod_Top_Dif_Bitacora <- resamples(modelos_top)
#' Com_Mod_Diff_Dif_Bitacora <- diff(Com_Mod_Top_Dif_Bitacora)
#' summary(Com_Mod_Diff_Dif_Bitacora)

# modelo_Dif_Encuesta <- tabla_Dif %>%
#   select(!c( "Carga_academica_efectiva", "Carga_Declarada_Encuesta", "Carga_Declarada_Bitacora", "Carga_Percibida_Encuesta", "Dif_Bitacora" )) |>
#   filter(!is.na(Dif_Encuesta))
# 
# modelo_Dif_Bitacora <- tabla_Dif |>
#   select(!c( "Carga_academica_efectiva", "Carga_Declarada_Encuesta", "Carga_Declarada_Bitacora", "Carga_Percibida_Encuesta", "Dif_Encuesta" )) |>
#   filter(!is.na(Dif_Bitacora))

# baseline_modelo <- function(datos, objetivos){
#   datos <- na.omit(datos)
#   
#   y <- datos[[objetivos]]
#   
#   pred <- rep(mean(y), length(y))
#   
#   rmse <- sqrt(mean((y - pred)^2))
#   mae <- mean(abs(y - pred))
#   list(
#     metodo = "Baseline (Media)",
#     algoritmo = NULL,
#     datos = datos,
#     objetivo = objetivos,
#     metricas = data.frame(
#       Metodo = "Baseline (Media)",
#       RMSE = rmse,
#       RMSE_SD = NA,
#       
#       MAE = mae,
#       MAE_SD = NA,
#       
#       R2 = 0,
#       R2_SD = NA
#     )
#   )
# }

# evaluar_modelo <- function(datos, objetivos, metodo, control){
#   
#   datos <- na.omit(datos)
#   datos_modelo <- datos |>
#     dplyr::select(-ID)
# 
#   if(metodo %in% modelos_escalados){
#     modelo <- tryCatch(
#       train(
#         as.formula(paste(objetivos, "~ .")),
#         data = datos_modelo,
#         method = metodo,
#         trControl = control,
#         metric = "RMSE",
#         preProcess = c("nzv","center","scale")
#       ), 
#       
#       error = function(e) {
#         message("Error en ", metodo)
#         message(e$message)
#         
#         message("Método: ", metodo)
#         message(conditionMessage(e))
#         traceback()
#         
#         return(NULL)
#       }
#     )
#   }else{
#     modelo <- tryCatch(
#       train(
#         as.formula(paste(objetivos, "~ .")),
#         data = datos_modelo,
#         method = metodo,
#         trControl = control,
#         metric = "RMSE",
#         preProcess = c("nzv")
#       ), 
#       
#       error = function(e){
#         message("Error en ", metodo)
#         message(e$message)
#         message(conditionMessage(e))
#         return(NULL)
#       }
#     )
#   }
#   
#   if(is.null(modelo)){
#     return(
#       list(
#         metodo = metodo,
#         algoritmo = modelo,
#         datos = datos_modelo,
#         objetivo = objetivos,
#         metricas = data.frame(
#           Metodo = metodo,
#           RMSE = NA,
#           RMSE_SD = NA,
#           
#           MAE = NA,
#           MAE_SD = NA,
#           
#           R2 = NA,
#           R2_SD = NA
#         )
#       )
#     )
#   }
#   
#   list(
#     # Cual es el metodo que se utilizo
#     metodo = metodo,
#     # Cual fue el entrenamiento
#     algoritmo = modelo,
#     # Los datos utilizados
#     datos = datos_modelo,
#     # Cual es el objetivo que se esta estudiando
#     objetivo = objetivos,
#     # Tabla con las metricas a comparar
#     metricas = data.frame(
#       Metodo = metodo,
#       RMSE = mean(modelo$resample$RMSE, na.rm = TRUE),
#       RMSE_SD = sd(modelo$resample$RMSE, na.rm = TRUE),
#   
#       MAE = mean(modelo$resample$MAE, na.rm = TRUE),
#       MAE_SD = sd(modelo$resample$MAE, na.rm = TRUE),
#       
#       R2 = mean(modelo$resample$R2_SSE, na.rm = TRUE),
#       R2_SD = sd(modelo$resample$R2_SSE,na.rm = TRUE)
#     )
#   )
# }


# tabla_medias <- data.frame(
#   Medición = c("Carga académica estimada mediante SCT.", 
#                "Carga académica declarada encuesta", 
#                "Carga académica declarada bitacora"),
#   Media = c(mean(tabla_descriptiva$Carga_academica_efectiva, na.rm = TRUE),
#             mean(tabla_descriptiva$Carga_Declarada_Encuesta, na.rm = TRUE),
#             mean(tabla_descriptiva$Carga_Declarada_Bitacora, na.rm = TRUE)),
#   
#   SD = c(sd(tabla_descriptiva$Carga_academica_efectiva, na.rm = TRUE),
#          sd(tabla_descriptiva$Carga_Declarada_Encuesta, na.rm = TRUE),
#          sd(tabla_descriptiva$Carga_Declarada_Bitacora, na.rm = TRUE)),
#   
#   Mediana = c(median(tabla_descriptiva$Carga_academica_efectiva, na.rm = TRUE),
#               median(tabla_descriptiva$Carga_Declarada_Encuesta, na.rm = TRUE),
#               median(tabla_descriptiva$Carga_Declarada_Bitacora, na.rm = TRUE))
# )


# cambio_nombres <- c(
#   "Ca.efectiva",
#   "Ca.Declarada-E",
#   "Ca.Declarada-B",
#   "Ca.Percibida"
#   )
# 
# colnames(correlación_1) <- cambio_nombres
# rownames(correlación_1) <- cambio_nombres
# 
# colnames(correlación_2) <- cambio_nombres
# rownames(correlación_2) <- cambio_nombres
# 
# colnames(correlación_3) <- cambio_nombres
# rownames(correlación_3) <- cambio_nombres
# 
# 
# # modelo para spearman
# 
# corrplot(
#   correlación_1,
#   method = "color",
#   type = "upper",
#   title = "Matriz Correlación Spearman",
#   tl.cex = 0.9,
#   outline = TRUE,
#   # diag = FALSE,
#   tl.srt = 45,
#   tl.offset = 0.9,
#   tl.pos = "lt",
#   tl.col = "Black",
#   mar = c(1,1,2.5,1)
# )
# 
# # Modelo para pearson
# 
# corrplot(
#   correlación_2,
#   method = "color",
#   type = "upper",
#   title = "Matriz Correlación pearson",
#   tl.cex = 0.9,
#   outline = TRUE,
#   diag = FALSE,
#   tl.srt = 45,
#   tl.offset = 0.9,
#   tl.pos = "lt",
#   tl.col = "Black",
#   mar = c(1,1,2.5,1)
# )
# 
# # modelo de kendall
# 
# corrplot(
#   correlación_3,
#   method = "color",
#   type = "upper",
#   title = "Matriz Correlación kendall",
#   tl.cex = 0.9,
#   outline = TRUE,
#   diag = FALSE,
#   tl.srt = 45,
#   tl.offset = 0.9,
#   tl.pos = "lt",
#   tl.col = "Black",
#   mar = c(1,1,2.5,1)
# )


#Coeficientes "Antiguos"
# variables <- tabla_descriptiva[
#   c(
#     "Carga_academica_efectiva",
#     "Carga_Declarada_Encuesta",
#     "Carga_Declarada_Bitacora",
#     "Carga_Percibida_Encuesta"
#   )
# ]
# 
# variables_carreras <- split(tabla_descriptiva, tabla_descriptiva$Carrera)
# 
# for (n in names(variables_carreras)) {
#   variables_carreras[[n]] <- variables_carreras[[n]][c(
#     "Carga_academica_efectiva",
#     "Carga_Declarada_Encuesta",
#     "Carga_Declarada_Bitacora",
#     "Carga_Percibida_Encuesta"
#   )]
# }
# 
# #Con spearman
# correlación_1 <- cor(
#   variables,
#   method = "spearman",
#   use = "pairwise.complete.obs"
# )
# 
# #Con pearson
# correlación_2 <- cor(
#   variables,
#   method = "pearson",
#   use = "pairwise.complete.obs"
# )
# #Con Kendall
# correlación_3 <- cor(
#   variables,
#   method = "kendall",
#   use = "pairwise.complete.obs"
# )
# 
# cambio_nombres <- c(
#   "Ca.efectiva",
#   "Ca.Declarada-E",
#   "Ca.Declarada-B",
#   "Ca.Percibida"
# )
# 
# matrices_carreras <- lapply(variables_carreras, function(df){
# 
#   colnames(df) <- cambio_nombres
#   list(
#     pearson = cor(
#       df,
#       method = "pearson",
#       use = "pairwise.complete.obs"
#     ),
#     spearman = cor(
#       df,
#       method = "spearman",
#       use = "pairwise.complete.obs"
#     ),
#     kendall = cor(
#       df,
#       method = "kendall",
#       use = "pairwise.complete.obs"
#     )
#   )
#   }
# )


# #'* Nota *
#  
# Nota_Lm <- explicar_modelo(comparacion_Nota$lm)
# Nota_Gbm <- explicar_modelo(comparacion_Nota$gbm)
# 
# #'* Efectiva *
# 
# Efectiva_lm <- explicar_modelo(comparacion_Efectiva$lm)
# Efectiva_pcr <- explicar_modelo(comparacion_Efectiva$pcr)
# Efectiva_pls <- explicar_modelo(comparacion_Efectiva$pls)
# 
# #'* Declarada Encuesta*
# 
# DeclaradaE_lm <- explicar_modelo(comparacion_Declarada_E$lm)
# DeclaradaE_knn <- explicar_modelo(comparacion_Declarada_E$knn)
# 
# #'* Declarada Bitácora*
# 
# DeclaradaB_lm <- explicar_modelo(comparacion_Declarada_B$lm)
# DeclaradaB_svmR <- explicar_modelo(comparacion_Declarada_B$svmRadial)
# 
# #'* Percibida*
# 
# Percibida_lm <- explicar_modelo(comparacion_Percibida$lm)

#Como el anterior, las tres son similares estadisticamente pero solo quedando que resalta la Ranger

#'   *Notas*
#   Selección de RMSE por el valor menor
#   Este fue para Nota Ridge
#    Se empezara con el la comparación

#  seleccion_modelo(Com_Mod_Diff_Nota, "svmRadial")

#   Tras revisar la primera opcion, nos revela que los modelos elegidos son estadisticamente similares
#   Aun asi se comprobara con los demas

#  seleccion_modelo(Com_Mod_Diff_Nota, "knn")
#  seleccion_modelo(Com_Mod_Diff_Nota, "cubist")
#  seleccion_modelo(Com_Mod_Diff_Nota, "pcr")
#  seleccion_modelo(Com_Mod_Diff_Nota, "rf")

#   Tras revisar con los demas modelos se puede confirmar que los modelos utilizados son estadisticamente similares
#   por lo cual el uso de cualquiera es aceptable

#'   *Efectiva*

#   Tras una primera revisada en el Top 5 de RMSE nos que da que el mejor es rf
#   por lo que hay que comprobar con los demas.

#  seleccion_modelo(Com_Mod_Diff_Efectiva, "rf")

#   Tras la primera prueba nos queda que rf, ranger, gbm y glmnet son estadisticamente similares
#   pero nos revela que cubist no lo supera
#   para se comprobara con los demas 

#  seleccion_modelo(Com_Mod_Diff_Efectiva, "ranger")
#  seleccion_modelo(Com_Mod_Diff_Efectiva, "gbm")
#  seleccion_modelo(Com_Mod_Diff_Efectiva, "glmnet")

#   Nos muestran que  el unico que no empata estadisticamente con cubist es ranger, los demas toman el mismo resultado

#  seleccion_modelo(Com_Mod_Diff_Efectiva, "cubist")

#   Nos queda que los mejores son ranger y rf para la carga academica efectiva

#'   *Declarada Encuesta*
#   Tras revisar el Top 5 ordenado por RMSE se nos muestra que el mejor es ridge
#   por lo que hay que comprobar con los demas.

#  seleccion_modelo(Com_Mod_Diff_Declarada_E, "ridge")

#   Se nos muestra que todos los demas modelos empatan estadisticamente con ridge, aun asi se comprobara con los demas

#  seleccion_modelo(Com_Mod_Diff_Declarada_E, "pls")
#  seleccion_modelo(Com_Mod_Diff_Declarada_E, "knn")
#  seleccion_modelo(Com_Mod_Diff_Declarada_E, "glmnet")
#  seleccion_modelo(Com_Mod_Diff_Declarada_E, "gbm")

#   Se nos muestra que los 5 modelos son estadisticamente similares, por lo que no hay un mejor

#'   *Declarada Bitacora*
#   Tras revisar el Top 5 ordenado por RMSE se nos muestra que el mejor es rf
#   por lo que hay que comprobar con los demas.

#  seleccion_modelo(Com_Mod_Diff_Declarada_B, "rf")

#   Se nos muestran que los modelos empatan estadisticamente, por lo que hay que comprobar con los demas

#  seleccion_modelo(Com_Mod_Diff_Declarada_B, "ranger")
#  seleccion_modelo(Com_Mod_Diff_Declarada_B, "gbm")
#  seleccion_modelo(Com_Mod_Diff_Declarada_B, "pcr")
#  seleccion_modelo(Com_Mod_Diff_Declarada_B, "pls ")

#   Se nos muestra que los 5 modelos son estadisticamente similares, por lo que no hay un mejor

#'   *Percibida*
#   Tras revisar el Top 5 ordenado por RMSE se nos muestra que el mejor es pls
#   por lo que hay que comprobar con los demas.

#  seleccion_modelo(Com_Mod_Diff_Percibida, "pls")

#   Se nos muestran que los modelos empatan estadisticamente, por lo que hay que comprobar con los demas

#  seleccion_modelo(Com_Mod_Diff_Percibida, "pcr")
#  seleccion_modelo(Com_Mod_Diff_Percibida, "cubist")
#  seleccion_modelo(Com_Mod_Diff_Percibida, "glmnet")
#  seleccion_modelo(Com_Mod_Diff_Percibida, "gbm")

#   Se nos muestra que los 5 modelos son estadisticamente similares, por lo que no hay un mejor

#  En resumen
#  Nota:        knn, svmRadical y pcr
#  Efectiva:    ranger y rf
#  Declarada_E: ridge, pls, knn, glmnet y gbm
#  Declarada_B: rf, ranger, gbm, pcr y pls
#  Percibida:   pls, pcr, cubist, glmnet y gbm

#  Curioso que el algoritmo que queremos usar no esta entre los mejores de ninguno

#   #' *Modelamiento NOTAS*
#   
#   #Entrenamiento de los modelos
#   control <- entrenar_modelo(modelo_nota)
#   comparacion_Nota <- c(
#     list(
#       baseline = baseline_modelo(modelo_nota, "Nota")),
#     setNames(lapply(metodos,\(x) evaluar_modelo(modelo_nota,"Nota",x,control)),metodos))
#   # Generación de la tabla comparativa
#   Com_Tab_Nota <- do.call(
#     rbind, 
#     lapply(comparacion_Nota, \(x) x$metricas)
#     )
#   rownames(Com_Tab_Nota) <- NULL
#   #- Los mejores 5
#   top_modelos <- Com_Tab_Nota |>
#     dplyr::arrange(RMSE) |>
#     dplyr::slice(1:5)
#   # Generación de comparación de los modelos
#   modelos <- Filter(
#     \(x) !is.null(x$algoritmo),
#     comparacion_Nota[-1]
#   )
#   modelos_train <- setNames(
#     lapply(modelos, \(x) x$algoritmo),
#     sapply(modelos, \(x) x$metodo)
#   )
#   Com_Mod_Nota <- resamples(modelos_train)
#   summary(Com_Mod_Nota)
#   bwplot(Com_Mod_Nota)
#   #- Los 5 mejores
#   modelos_top <- modelos_train[top_modelos[["Metodo"]]]
#   Com_Mod_Top_Nota <- resamples(modelos_top)
#   Com_Mod_Diff_Nota <- diff(Com_Mod_Top_Nota)
#   summary(Com_Mod_Diff_Nota)
#   
#   
#   
#   #' *Modelamiento EFECTIVA*
#   
#   #Entrenamiento de los modelos
#   control <- entrenar_modelo(modelo_Efectiva)
#   comparacion_Efectiva <- c(
#     list(
#       baseline = baseline_modelo(modelo_Efectiva, "Carga_academica_efectiva")),
#     setNames(lapply(metodos,\(x) evaluar_modelo(modelo_Efectiva,"Carga_academica_efectiva",x,control)),metodos))
#   
#   # Generación de la tabla comparativa
#   Com_Tab_Efectiva <- do.call(
#     rbind, 
#     lapply(comparacion_Efectiva, \(x) x$metricas)
#   )
#   rownames(Com_Tab_Efectiva) <- NULL
#   #- Los mejores 5
#   top_modelos <- Com_Tab_Efectiva |>
#     dplyr::arrange(RMSE) |>
#     dplyr::slice(1:5)
#   # Generación de comparación de los modelos
#   modelos <- Filter(
#     \(x) !is.null(x$algoritmo),
#     comparacion_Efectiva[-1]
#   )
#   modelos_train <- setNames(
#     lapply(modelos, \(x) x$algoritmo),
#     sapply(modelos, \(x) x$metodo)
#   )
#   Com_Mod_Efectiva <- resamples(modelos_train)
#   summary(Com_Mod_Efectiva)
#   bwplot(Com_Mod_Efectiva)
#   #- Los 5 mejores
#   modelos_top <- modelos_train[top_modelos[["Metodo"]]]
#   Com_Mod_Top_Efectiva <- resamples(modelos_top)
#   Com_Mod_Diff_Efectiva <- diff(Com_Mod_Top_Efectiva)
#   summary(Com_Mod_Diff_Efectiva)
#   
#   
#   
#   #' *Modelamiento DECLARADA ENCUESTA*
#   
#   #Entrenamiento de los modelos
#   control <- entrenar_modelo(modelo_Declarada_E)
#   comparacion_Declarada_E <- c(
#     list(
#       baseline = baseline_modelo(modelo_Declarada_E, "Carga_Declarada_Encuesta")),
#     setNames(lapply(metodos,\(x) evaluar_modelo(modelo_Declarada_E,"Carga_Declarada_Encuesta",x,control)),metodos))
#   # Generación de la tabla comparativa
#   Com_Tab_Declarada_E <- do.call(
#     rbind, 
#     lapply(comparacion_Declarada_E, \(x) x$metricas)
#   )
#   rownames(Com_Tab_Declarada_E) <- NULL
#   #- Los mejores 5
#   top_modelos <- Com_Tab_Declarada_E |>
#     dplyr::arrange(RMSE) |>
#     dplyr::slice(1:5)
#   # Generación de comparación de los modelos
#   modelos <- Filter(
#     \(x) !is.null(x$algoritmo),
#     comparacion_Declarada_E[-1]
#   )
#   modelos_train <- setNames(
#     lapply(modelos, \(x) x$algoritmo),
#     sapply(modelos, \(x) x$metodo)
#   )
#   Com_Mod_Declarada_E <- resamples(modelos_train)
#   summary(Com_Mod_Declarada_E)
#   bwplot(Com_Mod_Declarada_E)
#   #- Los 5 mejores
#   modelos_top <- modelos_train[top_modelos[["Metodo"]]]
#   Com_Mod_Top_Declarada_E <- resamples(modelos_top)
#   Com_Mod_Diff_Declarada_E <- diff(Com_Mod_Top_Declarada_E)
#   summary(Com_Mod_Diff_Declarada_E)
#   
#   
#   #' *Modelamiento DECLARADA BITACORA*
#   
#   #Entrenamiento de los modelos
#   control <- entrenar_modelo(modelo_Declarada_B)
#   comparacion_Declarada_B <- c(
#     list(
#       baseline = baseline_modelo(modelo_Declarada_B, "Carga_Declarada_Bitacora")),
#     setNames(lapply(metodos,\(x) evaluar_modelo(modelo_Declarada_B,"Carga_Declarada_Bitacora",x,control)),metodos))
#   # Generación de la tabla comparativa
#   Com_Tab_Declarada_B <- do.call(
#     rbind, 
#     lapply(comparacion_Declarada_B, \(x) x$metricas)
#   )
#   rownames(Com_Tab_Declarada_B) <- NULL
#   #- Los mejores 5
#   top_modelos <- Com_Tab_Declarada_B |>
#     dplyr::arrange(RMSE) |>
#     dplyr::slice(1:5)
#   # Generación de comparación de los modelos
#   modelos <- Filter(
#     \(x) !is.null(x$algoritmo),
#     comparacion_Declarada_B[-1]
#   )
#   modelos_train <- setNames(
#     lapply(modelos, \(x) x$algoritmo),
#     sapply(modelos, \(x) x$metodo)
#   )
#   Com_Mod_Declarada_B <- resamples(modelos_train)
#   summary(Com_Mod_Declarada_B)
#   bwplot(Com_Mod_Declarada_B)
#   #- Los 5 mejores
#   modelos_top <- modelos_train[top_modelos[["Metodo"]]]
#   Com_Mod_Top_Declarada_B <- resamples(modelos_top)
#   Com_Mod_Diff_Declarada_B <- diff(Com_Mod_Top_Declarada_B)
#   summary(Com_Mod_Diff_Declarada_B)
#   
#   #' *Modelamiento PERCIBIDA*
#   
#   #Entrenamiento de los modelos
#   control <- entrenar_modelo(modelo_Percibida)
#   comparacion_Percibida <- c(
#     list(
#       baseline = baseline_modelo(modelo_Percibida, "Carga_Percibida_Encuesta")),
#     setNames(lapply(metodos,\(x) evaluar_modelo(modelo_Percibida,"Carga_Percibida_Encuesta",x,control)),metodos))
#   # Generación de la tabla comparativa
#   Com_Tab_Percibida <- do.call(
#     rbind, 
#     lapply(comparacion_Percibida, \(x) x$metricas)
#   )
#   rownames(Com_Tab_Percibida) <- NULL
#   #- Los mejores 5
#   top_modelos <- Com_Tab_Percibida |>
#     dplyr::arrange(RMSE) |>
#     dplyr::slice(1:5)
#   # Generación de comparación de los modelos
#   modelos <- Filter(
#     \(x) !is.null(x$algoritmo),
#     comparacion_Percibida[-1]
#   )
#   modelos_train <- setNames(
#     lapply(modelos, \(x) x$algoritmo),
#     sapply(modelos, \(x) x$metodo)
#   )
#   Com_Mod_Percibida <- resamples(modelos_train)
#   summary(Com_Mod_Percibida)
#   bwplot(Com_Mod_Percibida)
#   #- Los 5 mejores
#   modelos_top <- modelos_train[top_modelos[["Metodo"]]]
#   Com_Mod_Top_Percibida <- resamples(modelos_top)
#   Com_Mod_Diff_Percibida <- diff(Com_Mod_Top_Percibida)
#   summary(Com_Mod_Diff_Percibida)


# evaluar_modelo <- function(datos, objetivo, metodo){
#   
#   datos <- na.omit(datos)
#   
#   folds <- groupKFold(
#     group = datos$ID,
#     k = 10
#   )
#   
#   control <- trainControl(
#     method = "cv",
#     number = 10,
#     index = folds
#   )
#   
#   datos_modelo <- datos |>
#     dplyr::select(-ID)
#   
#   # Se utiliza para que si hay un error no rompa toda la funcion
#   modelo <- tryCatch(
#     train(
#       as.formula(paste(objetivo,"~ .")),
#       data = datos_modelo,
#       method = metodo,
#       trControl = control
#     ),
#     error = function(e) return(NULL)
#   )
#   # En caso de que si hay error, hacer un data frame vacio
#   if(is.null(modelo)){
#     return(
#       list(
#         metodo = metodo,
#         algoritmo = modelo,
#         datos = datos,
#         objetivo = objetivo,
#         metricas = data.frame(
#           Metodo = metodo,
#           RMSE=NA,
#           MAE=NA,
#           R2=NA
#         )
#       )
#     )
#     
#   }
#   
#   list(
#     # Cual es el metodo que se utilizo
#     metodo = metodo,
#     # Cual fue el entrenamiento
#     algoritmo = modelo,
#     # Los datos utilizados
#     datos = datos,
#     # Cual es el objetivo que se esta estudiando
#     objetivo = objetivo,
#     # Tabla con las metricas a comparar
#     metricas = data.frame(
#       Metodo = metodo,
#       RMSE = min(modelo$results$RMSE, na.rm = TRUE),
#       MAE = min(modelo$results$MAE, na.rm = TRUE),
#       R2 = max(modelo$results$Rsquared, na.rm = TRUE)
#     )
#   )
# }


#' #'* Función *
#' 
#' explicar_modelo <- function(resultados, fila = 1){
#'   datos <- na.omit(resultados$datos)
#'   
#'   x <- datos[, !(names(resultados$datos) %in% resultados$objetivo)]
#'   y <- datos[[resultados$objetivo]]
#'   
#'   explainer <- explain(
#'     model = resultados$algoritmo,
#'     data = x,
#'     y = y,
#'     label = resultados$metodo,
#'     verbose = FALSE
#'   )
#'   
#'   # mp <- model_parts(explainer)
#'   
#'   mp <- model_parts(
#'     explainer,
#'     type = "raw"
#'   )
#'   
#'   # print(dim(resultados$datos))
#'   # 
#'   # print(ncol(x))
#'   # 
#'   # print(dim(mp))
#'   # 
#'   # print(head(mp, 15))
#'   
#'   grafico_mp <- plot(mp)
#'   print(plot(mp))
#'   
#'   shap <- predict_parts(
#'     explainer,
#'     new_observation = x[fila, ],
#'     type = "shap"
#'   )
#'   grafico_shap <- plot(shap)
#'   print(plot(shap))
#'   
#'   list(
#'     importancia = mp,
#'     shap = shap,
#'     grafico_mp = grafico_mp,
#'     grafico_shad = grafico_shap
#'   )
#' }


#PRUEBAS PARA LA BITACORA

# inconsistencias <- c()
# 
# for (i in 2:length(bitacora)) {
#   bitacora[[i]] <- bitacora[[i]][grepl("tiempo de estudio autonomo|asistencia a clases", bitacora[[i]]$categorización), ]
#   nombres_subcategoria <- c(unique(bitacora[[i]]$`subcategoría 1`), unique(bitacora[[i]]$`subcategoría 2`))
#   
#   if(length(nombres_subcategoria) != 0){
#     asignaturas_encontradas <- sapply(nombres_subcategoria, function(x){
#       sum(grepl(x, listaAsignaturas))
#     })
#     cat("bitacora ", i, "\n")
#     print(names(asignaturas_encontradas[asignaturas_encontradas ==0]))
#     inconsistencias <- c(inconsistencias, names(asignaturas_encontradas[asignaturas_encontradas == 0]))
#   }
# }
# 
# inconsistencias <- tibble(inconsistencias)
# inconsistencias <- inconsistencias |> filter(!is.na(inconsistencias))
# inconsistencias <- unique(inconsistencias)
# inconsistencias <- as.list(inconsistencias)
# 
# 
# porcentaje <- stringdistmatrix(
#   listaAsignaturas,
#   unlist(inconsistencias),
#   method = "jw"
# )
# row.names(porcentaje) <- listaAsignaturas
# colnames(porcentaje) <- unlist(inconsistencias)
# 
# data.frame(porcentaje)

#Prueba de cual es el metodo más preciso para el proyecto
# diccionario <- NULL
# 
# 
# jw <- stringdistmatrix(asignaturas_encuesta, listaAsignaturas, method = "jw")
# dl <- stringdistmatrix(asignaturas_encuesta, listaAsignaturas, method = "dl")
# lv <- stringdistmatrix(asignaturas_encuesta, listaAsignaturas, method = "lv")
# cos <- stringdistmatrix(asignaturas_encuesta, listaAsignaturas, method = "cosine")
# 
# porcentaje <- jw
# row.names(porcentaje) <- asignaturas_encuesta
# colnames(porcentaje) <- listaAsignaturas
# 
# mejor <- apply(porcentaje, 1, which.min)
# 
# diccionario <- data.frame(
#   Asignatura_mal = rownames(porcentaje),
#   Asignatura = colnames(porcentaje)[mejor],
#   Distancia = porcentaje[cbind(seq_len(nrow(porcentaje)), mejor)]
# )


#para el miercoles 1 de julio
#Revisar la forma de escribir de los estudiantes para semejarlo a los nombres de nota
#comparar la cantidad de asignaturas obtenidas dentro de la bitacora con los de la encuesta y ver los problematicos
#pedirle la informacion del sct chile al profesor


#Pasos para agregar las horas de la bitacora a la tabla discriptiva
# 1- Encontrar una forma de leer todas las paginas de un excel
# 2- ver una forma de entrar a cada una de las paginas del excel y modificarlas
# 3- Ver una forma de eliminar todas las filas que no contengan el valor deseado (En este caso "Tiempo de estudio autonomo")
# 4- ver una forma de contar la cantidad de ocurrencias similares en las actividades hechas
# 5- Multiplicar la cantidad de ocurrencias de cada actividad con 15 para encontrar los minutos dedicados.
# 6- por ultimo agregar las horas dedicadas a cada asignatura a la tabla descriptiva.







# Se elimina las columnas puestas en !
#debio a los datos entregados en las columnas puestas en !, que entregan datos
#irrelevantes para lo que se busca encontrar.
encuesta <- encuesta[ , !(names(encuesta) %in% c("Dirección de correo electrónico","A continuación, indique su interés en participar en esta investigación.", "Nombre establecimiento escolar de egreso", "Marca temporal", "¿Por qué dedicó más tiempo a esa asignatura?","¿Por qué dedicó menos tiempo a esa(s) asignatura?"))]



#Datos faltantes/NA
#debido a que hay estudiantes, que por diferentes razones, no estan cursando las
#seis asignaturas disponibles en el semestre, por lo que tubieron que omitir algunas
#respuestas, con ello se remplazara los NA por la opcion "omision"
cols <- setdiff(names(encuesta), "ID")

encuesta[cols]<-lapply(
  encuesta[cols],
  function(x){
    x[is.na(x)]<- "omision"
    x
  }
)



#Cluster no usado(Momentariamente)

#Se esta generando diferentes algoritmos para encontrar la cantidad optima de los cluster a usar

set.seed(10403)

#Primero se esta utilizando en metodo del codo
costos <- c()
for(k in 2:20){
  km <- kmodes(encuesta,
               modes = k,
               iter.max = 100)
  costos[k] <- km$withindiff
}
plot(
  2:20,
  costos[2:20],
  type = "b",
  xlab = "numero de clusters",
  ylab = "within-cluster dissmilary"
)


encuesta_factor <- encuesta
encuesta_factor[] <- lapply(encuesta_factor,factor)

d <- daisy(encuesta_factor,
           metric = "gower")
sil_prom<-c()
for (k in 2:20) {
  km <- kmodes(encuesta, k)
  sil <- silhouette(km$cluster, d)
  sil_prom[k] <- mean(sil[,3])
}

plot(
  1:20,
  sil_prom,
  type = "b",
  pch = 19,
  xlab = "Numero de cluster",
  ylab = "silhouette promedio"
)

colores <- distinctColorPalette(50)
prueba2 <- MCA(encuesta, graph = FALSE)

km <- kmodes(encuesta, 2, iter.max = 100)
fviz_mfa_ind(prueba2,
             habillage = factor(km$cluster),
             addEllipses = TRUE)

componente <- as.data.frame(table(km$cluster))
tabla2 <- ggplot(componente, aes(Var1, Freq)) + geom_col()
print(tabla2)

sil_score <- silhouette(km$cluster, d)
plot(sil_score, main = "silhouette plot", col = colores[1:2])




#En caso de necesitar hacer multiples graficos de diferentes
#tamaños de clusters


#prueba3 <- list()
#cl <- list()
# for (i in 2:10) {
#   # Se esta Generando multiples cluster con distinto punto
#   # de inicio
#
#   cl <-  append(cl, list(kmodes(encuesta, i)))
#   
#
#   #se esta utilizando MCA/PCA para ejemplificar como se
#   #esta relacionando los cluster
#
#   tabla1 <-   fviz_mca_ind(
#     prueba2,
#     habillage = factor(cl[[i-1]]$cluster),
#     addEllipses = TRUE
#   )
#   print(tabla1)
# 
#
#   # Se graficara el tamaño de los cluster generados tras
#   # el kmodes, utilizando un grafico de barras
#
#   prueba3 <- append(prueba3, list(as.data.frame(table(cl[[i-1]]$cluster))))
#   tabla2 <-   ggplot(prueba3[[i-1]], aes(Var1, Freq)) +
#     geom_col()
#   print(tabla2)
# 
#
#   # Prueba de seleccionar los cluster a usar
#   # Se utilizara en esta ocación la funcion de siluheta
#
#   sil_score <- silhouette(cl[[i-1]]$cluster, dis_matrix)
#   tabla3 <- plot(sil_score, main = "Silhouette Plot", col = colores[1:i])
# }



#Ahora hacer un dummy de la encuesta

encuesta_limpia <- dummy_columns(
  encuesta,
  select_columns = names(encuesta)[!(names(encuesta) %in% c("ID","¿A qué asignatura(s) le dedicó menos tiempo?"))],
  split = ", ",
  remove_selected_columns = TRUE,
)

encuesta_limpia <- cSplit_e(
  encuesta_limpia,
  "¿A qué asignatura(s) le dedicó menos tiempo?",
  sep = ",",
  type = "character",
  fill = 0,
  drop = TRUE
) 

cols <- setdiff(names(encuesta_limpia), "ID")

encuesta_limpia[cols]<-lapply(
  encuesta_limpia[cols],
  function(x){
    x[is.na(x)]<-0
    x
  }
)

#Esto es para modificar los nombres de las columnas, primero quitando los "_" y luego estandarizando las escritura
names(encuesta_limpia)<- sub("_", " / ", names(encuesta_limpia), perl = TRUE)

#fase 1
# venir a las charlas de estudiantes defendiendo.
# Hacer un plan descriptivo que contiene:
# - la carga academica efectiva.
# - carga academica declarada (encuesta, horas dichas).
# - carga academica declarada (Bitacora)
# - carga academica percibida (encuesta)
# - Notas del estudiantado
# se puede organizar en carrera
# se puede organizar por asignaturas
#
# martes cobrarle al profesor el sct de las carreras y asignatura.
# hacer un analisis descriptiva
# Realizar un coeficiente de correlacion a la tabla desarrollada

#se puede hacer una estadistica 
#se puede usar un coeficiente de correlacion


#segunda fase
# crear una caracterización de los estudiantes agrupando datos personales en comparación a como estos afectan a la carga academica