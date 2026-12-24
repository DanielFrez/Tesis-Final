## Organización del código

El código de la investigación se encuentra organizado en secciones numeradas que permiten identificar las distintas etapas del procesamiento y análisis de los datos.

| Sección | Descripción |
|---|---|
| 00. Configuración del entorno | Instalación y carga de los paquetes de R requeridos para la ejecución del código. |
| 01. Importación de los datos | Configuración de rutas relativas, verificación de los archivos requeridos e importación de las fuentes de información. |
| 02. Funciones auxiliares | Funciones de limpieza, normalización, codificación de variables, ajuste de porcentajes y procedimientos estadísticos utilizados durante la investigación. |
| 03. Procesamiento de datos | Preparación y estandarización de las cuatro fuentes de información utilizadas en la investigación. |
| 03.1. Estandarización de las notas | Normalización de los nombres de las asignaturas y transformación de las calificaciones a valores numéricos. |
| 03.2. Estandarización de los SCT | Normalización de la información curricular y conversión de créditos SCT a horas cronológicas semanales. |
| 03.3. Estandarización de la encuesta | Eliminación de respuestas duplicadas, selección de la muestra, homologación de asignaturas, ajuste de porcentajes de dedicación y conversión de la carga declarada a horas semanales. |
| 03.4. Estandarización de la bitácora | Limpieza de los registros de actividades, normalización de texto y separación de subcategorías múltiples. |
| 04. Integración de datos | Construcción, homologación, integración y validación de las fuentes de información bajo la unidad de análisis Estudiante–Asignatura. |
| 04.1–04.4 | Construcción de las tablas de calificaciones, encuesta y factores externos y perceptivos, junto con la verificación de correspondencias entre encuesta y notas. |
| 04.5–04.11 | Construcción de la tabla de bitácora, aplicación de diccionarios de homologación, cálculo de horas semanales y revisión de correspondencias aceptadas, corregidas y rechazadas. |
| 04.12–04.14 | Construcción de la base integrada, verificación de las observaciones y comprobación de la integridad de los datos. |
| 05. Análisis correlacional | Evaluación de las relaciones entre las medidas de carga académica. |
| 05.1–05.3 | Definición de las variables, estimación de las correlaciones de Pearson, Spearman y Kendall, y construcción de intervalos de confianza mediante 2000 réplicas bootstrap agrupadas por estudiante. |
| 05.4 | Contraste de la hipótesis de trabajo mediante la comparación de correlaciones de Pearson sobre observaciones comunes. |
| 05.5–05.6 | Generación de matrices gráficas de correlación y representación conjunta de los coeficientes e intervalos de confianza. |
| 06. Preparación de las bases estadísticas y evaluación de datos faltantes | Preparación de las variables utilizadas en los análisis estadísticos y predictivos, y evaluación de posibles diferencias entre estudiantes con y sin registros de bitácora. |
| 06.1–06.7 | Integración, codificación y preparación de las variables utilizadas en los análisis estadísticos y predictivos. |
| 06.8–06.9 | Construcción de una base a nivel de estudiante y selección de variables para evaluar el posible sesgo asociado a la disponibilidad de registros de bitácora. |
| 06.10–06.11 | Comparación de estudiantes con y sin registros de bitácora mediante las pruebas de Fisher y Wilcoxon. |
| 06.12–06.13 | Ajuste por comparaciones múltiples mediante Benjamini-Hochberg, presentación y almacenamiento de los resultados. |
| 07. Análisis de discrepancias | Comparación de la carga académica declarada mediante encuesta y bitácora respecto de la carga académica estimada mediante SCT. |
| 07.1–07.3 | Cálculo de las discrepancias, construcción de estadísticos descriptivos y representación de sus distribuciones mediante histogramas. |
| 07.4–07.6 | Análisis de Bland–Altman, estimación de límites de acuerdo y evaluación de la asociación entre las diferencias y los promedios de las medidas. |
| 07.7–07.10 | Construcción de gráficos con límites de acuerdo condicionales y constantes, presentación de resultados y diagnóstico de los modelos. |
| 07.11 | Almacenamiento de las tablas y gráficos generados durante el análisis de discrepancias. |
| 08. Análisis de sensibilidad | Evaluación de la influencia de las decisiones metodológicas sobre las discrepancias de carga académica. |
| 08.1–08.4 | Comparación de escenarios de 15, 17 y 18 semanas, considerando 17 semanas como escenario principal, estimación de estadísticos descriptivos, intervalos de confianza y proporciones de discrepancias. |
| 08.5–08.8 | Análisis complementarios según la cobertura temporal de la bitácora y la utilización de un denominador alternativo para el cálculo de horas semanales. |
| 08.9–08.13 | Preparación, ajuste y diagnóstico de modelos mixtos para los análisis de sensibilidad complementarios. |
| 08.14–08.15 | Consolidación de resultados y verificación de los modelos seleccionados para los análisis de sensibilidad. |
| 09. Modelos de efectos mixtos | Evaluación de los factores asociados a las discrepancias entre la carga académica declarada y la estimada mediante SCT. |
| 09.1–09.2 | Preparación de las variables explicativas y selección de casos completos para la modelación. |
| 09.3–09.4 | Ajuste de los modelos mixtos candidatos para las discrepancias Encuesta–SCT y Bitácora–SCT. |
| 09.5–09.7 | Comparación de los modelos, verificación de la compensación de las discrepancias y selección de los modelos principales. |
| 09.8–09.9 | Estimación de los efectos fijos, componentes de varianza y diagnóstico de los residuos. |
| 09.10–09.11 | Estimación de intervalos de confianza mediante bootstrap agrupado por estudiante y ajuste por comparaciones múltiples. |
| 09.12–09.15 | Análisis complementario de sensibilidad a la heterocedasticidad de los modelos de Bitácora–SCT. |
| 09.16–09.19 | Generación de gráficos de residuos, gráficos Q-Q y representación de los coeficientes de los modelos seleccionados. |
| 10. Modelos predictivos | Evaluación de la capacidad predictiva de las discrepancias de carga académica mediante distintos métodos de regresión y validación cruzada agrupada por estudiante. |
| 10.1–10.5 | Configuración de los métodos y definición de funciones de entrenamiento, evaluación, comparación con el modelo de referencia y estabilidad predictiva. |
| 10.6 | Preparación general de las variables utilizadas en los análisis predictivos. |
| 10.7–10.13 | Entrenamiento y evaluación de los modelos de Encuesta–SCT, incluyendo el escenario de sensibilidad sin percepciones por asignatura. |
| 10.14–10.20 | Entrenamiento y evaluación de los modelos de Bitácora–SCT, incluyendo el escenario de sensibilidad sin variables indicadoras de asignatura. |
| 10.21–10.24 | Verificación de las particiones, consolidación de los resultados de estabilidad predictiva y comprobación de los predictores utilizados. |
| 10.25–10.29 | Construcción y almacenamiento de los gráficos de desempeño predictivo y cálculo del RMSE medio del modelo de referencia. |
| 11. Análisis de la variabilidad de las discrepancias por estudiante | Evaluación de la dirección, magnitud y variabilidad de las discrepancias entre las asignaturas cursadas por cada estudiante. |
| 11.1–11.5 | Construcción de indicadores individuales, evaluación de la cobertura y selección de estudiantes para los análisis posteriores. |
| 11.6–11.9 | Análisis descriptivo de la variabilidad de Encuesta–SCT, evaluación de su relación con las características estructurales de la carga académica y análisis de redundancia entre estas características. |
| 11.10–11.13 | Evaluación exploratoria de posibles agrupamientos mediante PAM, silueta y estadístico Gap, junto con la descripción de los indicadores individuales de Bitácora–SCT. |
| 11.14–11.19 | Integración de características individuales y evaluación de sus asociaciones con los indicadores de discrepancia. |
| 11.20–11.24 | Modelos de asociaciones perceptivas ajustadas por características estructurales, diagnóstico y análisis de sensibilidad mediante errores estándar robustos HC3 y exclusión sucesiva de observaciones. |
| 11.25–11.28 | Construcción y exportación de los gráficos de variabilidad y del estadístico Gap. |
| 12. Análisis descriptivo de las discrepancias por asignatura | Construcción de los estadísticos descriptivos de las discrepancias Encuesta–SCT y Bitácora–SCT según asignatura. |

El código debe ejecutarse secuencialmente desde la carpeta raíz del repositorio, debido a las dependencias existentes entre las etapas de procesamiento y análisis.

## Archivos de datos requeridos

Para ejecutar los procedimientos de procesamiento y análisis, se requiere disponer de los cuatro archivos originales utilizados en la investigación, los cuales deben ubicarse en la carpeta `datos/`, dentro del directorio raíz del repositorio.

| Archivo | Contenido |
|---|---|
| `Dato Relevante 1. Respuestas Encuesta DeterminaUSACH (anonimizado).xlsx` | Respuestas de la encuesta, antecedentes personales y académicos, porcentajes de dedicación por asignatura y variables perceptivas. |
| `Dato Relevante 2. DatosCategorizadosBitácoras.xlsx` | Registros de actividades de los estudiantes en intervalos de 15 minutos, organizados en hojas de cálculo individuales. |
| `Dato Relevante 3. Cursos - Notas - 2_2023.xlsx` | Identificadores de los estudiantes, asignaturas cursadas y calificaciones finales correspondientes al segundo semestre de 2023. |
| `Dato Relevante 4. Sct - Asignaturas.xlsx` | Información curricular de las asignaturas, créditos SCT y distribución de horas de teoría, ejercicios y laboratorio (TEL). |

Los archivos originales no se incluyen en el repositorio debido a las restricciones de acceso y confidencialidad de los datos utilizados en la investigación. Su disponibilidad debe gestionarse mediante los responsables de las fuentes de información.


### Estructura de los archivos de datos

Los nombres de las columnas que se presentan a continuación corresponden a los encabezados originales de los archivos, antes de aplicar los procedimientos de limpieza, normalización y estandarización implementados en el código.

#### Encuesta

Archivo: `Dato Relevante 1. Respuestas Encuesta DeterminaUSACH (anonimizado).xlsx`

El archivo contiene 63 columnas, organizadas en antecedentes generales, características personales y académicas, percepciones sobre el semestre y respuestas específicas para un máximo de seis asignaturas.

| Columnas | Encabezado original |
|---|---|
| 1 | Marca temporal |
| 2 | Dirección de correo electrónico |
| 3 | ID |
| 4 | A continuación, indique su interés en participar en esta investigación. |
| 5 | ¿Tiene alguna(s) persona(s) bajo su responsabilidad (cónyugue, familiar, entre otros)? |
| 6 | En relación al tiempo de traslado desde y hacia la Universidad, ¿cuánto tiempo invierte diariamente? |
| 7 | ¿Tuvo, durante el semestre, problemas de salud crónicos o relevantes (incluye condiciones médicas y psicológicas) que haya(n) incidido en el desempeño y tiempo dedicado a las actividades (académicas, personales y laborales)? |
| 8 | ¿Cuál es su principal fuente de financiamiento de sus estudios? |
| 9 | Año de ingreso a la USACH |
| 10 | Carrera |
| 11 | Nivel que cursa actualmente en la carrera (corresponde a la asignatura de nivel mas bajo) |
| 12 | Nombre establecimiento escolar de egreso |
| 13 | Tipo establecimiento escolar de egreso |
| 14 | Expresa qué tan de acuerdo o en desacuerdo estás con las siguientes afirmaciones. [La carga académica de este semestre es bastante abrumadora.] |
| 15 | Expresa qué tan de acuerdo o en desacuerdo estás con las siguientes afirmaciones. [Considero que no tengo suficiente tiempo para completar mis tareas académicas.] |
| 16 | Expresa qué tan de acuerdo o en desacuerdo estás con las siguientes afirmaciones. [Generalmente me siento estresado/a por las tareas asignadas.] |
| 17 | ¿A qué asignatura has dedicado más tiempo durante este semestre? |
| 18 | ¿Por qué dedicó más tiempo a esa asignatura? |
| 19 | La cantidad de trabajo, en esa asignatura a la que dedicó más tiempo, afectó negativamente la calidad de tu aprendizaje |
| 20 | ¿A qué asignatura(s) le dedicó menos tiempo? |
| 21 | ¿Por qué dedicó menos tiempo a esa(s) asignatura? |
| 22–27 | Asignatura n |
| 28–33 | Indique a continuación el porcentaje de tiempo total que dedicó a cada asignatura de este semestre, procurando que la suma de todas las asignaturas sea un 100%  [Asignatura n] |
| 34–39 | El nivel de carga académica de la asignatura fue bastante abrumadora. [Asignatura n] |
| 40–45 | Esta asignatura tuvo una dificultad muy alta. [Asignatura n] |
| 46–51 | Esta asignatura tuvo una importancia muy alta durante este semestre. [Asignatura n] |
| 52–57 | Esta asignatura me generó niveles de motivación muy alta durante el semestre. [Asignatura n] |
| 58–63 | La dedicación a la asignatura fue proporción al rendimiento obtenido.  [Asignatura n] |

En las columnas 22 a 63, `n` representa un número entero entre 1 y 6. Cada grupo contiene seis columnas independientes, correspondientes a las asignaturas declaradas por el estudiante.

Los encabezados conservan la redacción original del instrumento de recopilación de datos, incluyendo sus particularidades ortográficas y gramaticales.


#### Bitácora

Archivo: `Dato Relevante 2. DatosCategorizadosBitácoras.xlsx`

El archivo contiene dos estructuras de hojas de cálculo: una correspondiente a información general sobre los estudiantes y sus actividades, y otra correspondiente a los registros individuales de actividades.

**Estructura de información general**

| Columna | Encabezado original |
|---|---|
| 1 | id |
| 2 | estado |
| 3 | carrera |
| 4 | registra realización de ayudantias |
| 5 | registra realización de trabajo / voluntariado |
| 6 | registra realización tareas del hogar |
| 7 | registra realización de deporte |
| 8 | registra relaciones sociales |
| 9 | registra desayuno |
| 10 | registra almuerzo |
| 11 | registra once |
| 12 | registra cena |
| 13 | toma descansos |

**Estructura de los registros individuales de actividades**

| Columna | Encabezado original | Descripción |
|---|---|---|
| 1 | ID | Identificador del estudiante. |
| 2 | hora inicio | Hora de inicio del intervalo registrado. |
| 3 | hora término | Hora de término del intervalo registrado. |
| 4 | fecha | Fecha del registro. |
| 5 | día | Día asociado al registro. |
| 6 | actividad_rep_estudiante | Descripción de la actividad reportada por el estudiante. |
| 7 | categorización | Categoría asignada a la actividad. |
| 8 | subcategoría | Clasificación específica de la actividad registrada. |

Los registros de actividades se encuentran organizados en intervalos de 15 minutos. Para estimar la carga académica declarada mediante bitácora, se seleccionan los registros correspondientes a las categorías de tiempo de estudio autónomo y asistencia a clases, siguiendo los procedimientos de homologación y procesamiento implementados en el código.


#### Calificaciones finales

Archivo: `Dato Relevante 3. Cursos - Notas - 2_2023.xlsx`

El archivo contiene 14 columnas, correspondientes a la identificación del estudiante y hasta seis pares de asignaturas y calificaciones finales.

| Columna | Encabezado original | Descripción |
|---|---|---|
| 1 | NOMBRE | Nombre del estudiante. |
| 2 | CÓDIGO | Identificador del estudiante. |
| 3 | CURSO 1 | Primera asignatura. |
| 4 | NOTA 1 | Calificación de la primera asignatura. |
| 5 | CURSO 2 | Segunda asignatura. |
| 6 | NOTA 2 | Calificación de la segunda asignatura. |
| 7 | CURSO 3 | Tercera asignatura. |
| 8 | NOTA 3 | Calificación de la tercera asignatura. |
| 9 | CURSO 4 | Cuarta asignatura. |
| 10 | NOTA 4 | Calificación de la cuarta asignatura. |
| 11 | CURSO 5 | Quinta asignatura. |
| 12 | NOTA 5 | Calificación de la quinta asignatura. |
| 13 | CURSO 6 | Sexta asignatura. |
| 14 | NOTA 6 | Calificación de la sexta asignatura. |

Durante el procesamiento, los pares de asignaturas y calificaciones se reorganizan bajo la unidad de análisis Estudiante–Asignatura, utilizando el identificador del estudiante y los nombres de las asignaturas previamente estandarizados.


#### Información curricular y créditos SCT

Archivo: `Dato Relevante 4. Sct - Asignaturas.xlsx`

El archivo fue construido a partir de los programas de asignatura proporcionados por el profesor guía y contiene cuatro columnas.

| Columna | Encabezado original | Descripción |
|---|---|---|
| 1 | Carrera | Carrera a la que pertenece la asignatura. |
| 2 | Asignatura | Nombre de la asignatura. |
| 3 | Carga_academica_efectiva | Cantidad de créditos SCT asociados a la asignatura antes de su conversión a horas semanales. |
| 4 | TEL | Distribución de horas de teoría, ejercicios y laboratorio. |

El nombre original de la columna `Carga_academica_efectiva` se conserva por compatibilidad con los procedimientos implementados en el código. En la memoria, la medida obtenida después de la conversión se denomina carga académica estimada mediante SCT.

La conversión de créditos SCT a horas cronológicas semanales considera los siguientes parámetros:

| Parámetro | Valor |
|---|---|
| Horas cronológicas por crédito SCT | 30 |
| Número de semanas del escenario principal | 17 |
| Número de semanas de los escenarios de sensibilidad | 15, 17 y 18 |

La integración de esta fuente con las demás bases de información se realiza mediante la combinación Carrera–Asignatura, después de aplicar los procedimientos de estandarización correspondientes.



## Correspondencia entre el código y los resultados de la memoria

Las siguientes tablas identifican las secciones del código relacionadas con la obtención de los resultados presentados en la memoria. Esta correspondencia permite localizar los procedimientos utilizados para calcular los resultados numéricos y generar las visualizaciones.

Las tablas de la memoria fueron elaboradas en LaTeX a partir de los resultados obtenidos mediante R, por lo que su formato final no necesariamente se genera de manera automática durante la ejecución del código.

### Resultados del capítulo de Desarrollo

| Sección del código | Tabla o figura de la memoria | Resultado |
|---|---|---|
| 04.5–04.14 | Tabla 2.5 | Distribución de las combinaciones Estudiante–Asignatura según la cantidad de semanas registradas en la bitácora. |
| 06.8–06.13 | Tabla 2.6 | Comparación entre estudiantes con y sin información de bitácora. |
| 05.1–05.3 | Tabla 2.7 | Correlaciones entre las medidas de carga académica. |
| 05.5–05.6 | Figura 2.1 | Representación gráfica de las correlaciones entre las medidas de carga académica. |
| 05.4 | Tabla 2.8 | Contraste de la diferencia entre las correlaciones de la carga percibida con la bitácora y con SCT. |
| 07.1–07.3 | Tabla 2.9 | Estadísticos descriptivos de las discrepancias respecto de la carga estimada mediante SCT. |
| 07.1–07.3 | Figuras 2.2 y 2.3 | Distribuciones de las discrepancias Encuesta–SCT y Bitácora–SCT. |
| 07.4–07.6 | Tabla 2.10 | Resultados del análisis de Bland–Altman convencional. |
| 07.4–07.6 | Tabla 2.11 | Resultados del análisis de Bland–Altman mediante regresión. |
| 07.7–07.11 | Figuras 2.4 y 2.5 | Representación gráfica del análisis de Bland–Altman mediante regresión para Encuesta–SCT y Bitácora–SCT. |
| 08.1–08.4 | Tabla 2.12 | Sensibilidad de las discrepancias según el número de semanas considerado. |
| 08.1–08.4 | Tabla 2.13 | Diferencias medias e intervalos de confianza según el escenario de semanas para Bitácora–SCT. |
| 08.1–08.4 | Tabla 2.14 | Proporciones de discrepancias negativas e intervalos de confianza según el escenario de semanas. |
| 08.5–08.8 | Tabla 2.15 | Sensibilidad de las discrepancias según la cobertura temporal de la bitácora. |
| 08.9–08.15 | Tabla 2.16 | Intervalos de confianza de las discrepancias según la cobertura temporal y el denominador de la bitácora. |
| 08.5–08.8 | Tabla 2.17 | Sensibilidad de las discrepancias según el criterio utilizado para determinar las semanas del denominador. |
| 09.3–09.7 | Tabla 2.18 | Comparación de los modelos lineales mixtos candidatos. |
| 09.8–09.11 | Tabla 2.19 | Resultados del modelo Perceptual para Encuesta–SCT. |
| 09.8–09.11 | Tabla 2.20 | Resultados del modelo Perceptual para Bitácora–SCT. |
| 09.16–09.19 | Figuras 2.6 y 2.7 | Representación de los coeficientes estimados de los modelos Perceptual seleccionados. |
| 10.7–10.24 | Tabla 2.21 | Resumen del desempeño predictivo de los algoritmos evaluados. |
| 10.25–10.29 | Figuras 2.8 y 2.9 | Desempeño predictivo de los algoritmos para Encuesta–SCT y Bitácora–SCT, incluyendo los escenarios de sensibilidad. |
| 11.1–11.5 | Tabla 2.22 | Cobertura de las fuentes utilizadas para el análisis de la variabilidad. |
| 11.6 | Tabla 2.23 | Distribución de las desviaciones estándar individuales de las discrepancias Encuesta–SCT. |
| 11.25–11.28 | Figura 2.10 | Distribución de los estudiantes según la variabilidad de las discrepancias Encuesta–SCT. |
| 11.7–11.9 | Tabla 2.24 | Asociación entre las características estructurales y la variabilidad de las discrepancias Encuesta–SCT. |
| 11.8 | Tabla 2.25 | Modelo estructural de la variabilidad de las discrepancias Encuesta–SCT. |
| 11.12–11.13 | Tabla 2.26 | Distribución de las características individuales de las discrepancias Bitácora–SCT. |
| 11.25–11.28 | Figura 2.11 | Distribución de los estudiantes según la discrepancia media y la variabilidad de las discrepancias Bitácora–SCT. |
| 11.10–11.11 | Tabla 2.27 | Evaluación de la estructura de agrupamiento mediante silueta y estadístico Gap. |
| 11.25–11.28 | Figura 2.12 | Evaluación del número de grupos mediante el estadístico Gap para Bitácora–SCT. |
| 11.14–11.19 | Tabla 2.28 | Principales asociaciones entre las discrepancias individuales y las características estudiantiles. |
| 11.20–11.24 | Tabla 2.29 | Asociaciones perceptuales ajustadas por las características estructurales de las asignaturas. |

### Resultados complementarios de los anexos

| Sección del código | Tabla o figura de la memoria | Resultado |
|---|---|---|
| 03.3 | Tabla A.2 | Casos con mayor distancia encontrados en el diccionario de asignaturas de encuesta. |
| 03.3 y 06.1–06.7 | Tablas A.3 y A.4 | Abreviación y codificación de los nombres y valores de las variables. |
| 04.5–04.11 | Tabla A.5 | Casos académicos ambiguos identificados durante la homologación de asignaturas de bitácora. |
| 04.5–04.11 | Tabla A.6 | Correspondencias rechazadas durante la homologación de asignaturas de bitácora. |
| 03.3 | Tabla A.7 | Respuestas con porcentajes originales cuya suma superaba el 100%. |
| 05.1–05.3 | Tabla A.8 | Resultados completos de las correlaciones entre las medidas de carga académica. |
| 09.16–09.19 | Figura A.2 | Gráficos de residuos frente a valores ajustados y Q-Q del modelo Perceptual Encuesta–SCT. |
| 09.16–09.19 | Figura A.3 | Gráficos de residuos frente a valores ajustados y Q-Q del modelo Perceptual Bitácora–SCT. |
| 09.12–09.15 | Tabla A.9 | Sensibilidad de los coeficientes del modelo Perceptual Bitácora–SCT a la estructura de varianza residual. |
| 09.12–09.19 | Figura A.4 | Comparación de los diagnósticos residuales del modelo Perceptual Bitácora–SCT según la estructura de varianza residual. |
| 10.7–10.13 | Tabla A.10 | Desempeño predictivo de los algoritmos para Encuesta–SCT. |
| 10.7–10.13 | Tabla A.11 | Desempeño predictivo para Encuesta–SCT sin variables perceptuales medidas por asignatura. |
| 10.14–10.20 | Tabla A.12 | Desempeño predictivo de los algoritmos para Bitácora–SCT. |
| 10.14–10.20 | Tabla A.13 | Desempeño predictivo para Bitácora–SCT sin Asignatura. |
| 10.7–10.13 y 10.21–10.24 | Tabla A.14 | Comparación pareada del desempeño predictivo respecto del modelo de referencia para Encuesta–SCT. |
| 10.14–10.24 | Tabla A.15 | Comparación pareada del desempeño predictivo respecto del modelo de referencia para Bitácora–SCT. |
| 11.14–11.19 | Tabla A.16 | Asociaciones entre las características estudiantiles y la variabilidad de las discrepancias Encuesta–SCT. |
| 11.14–11.19 | Tabla A.17 | Asociaciones entre las características estudiantiles y la discrepancia media Bitácora–SCT. |
| 11.14–11.19 | Tabla A.18 | Asociaciones entre las características estudiantiles y la variabilidad de las discrepancias Bitácora–SCT. |
| 11.8 | Tabla A.19 | Modelo estructural de la variabilidad Encuesta–SCT con transformación logarítmica. |
| 11.22–11.23 | Tabla A.20 | Diagnósticos de los modelos de regresión de la variabilidad Encuesta–SCT. |
| 11.24 | Tabla A.21 | Sensibilidad de los coeficientes frente a la exclusión individual de estudiantes. |
| 12 | Tabla A.22 | Estadísticos descriptivos de las discrepancias Encuesta–SCT según asignatura. |
| 12 | Tabla A.23 | Estadísticos descriptivos de las discrepancias Bitácora–SCT según asignatura. |
| 00–01 y configuración de los procedimientos de análisis | Tablas A.24–A.26 | Documentación del entorno computacional, versiones de los paquetes y configuración de los procedimientos estadísticos y predictivos. |

Las tablas 2.1–2.4 y A.1 corresponden a la descripción de las fuentes de información, mientras que la Figura A.1 corresponde a la revisión de la literatura. Estos elementos fueron elaborados como parte de la documentación metodológica y no constituyen resultados de los procedimientos estadísticos implementados en R.

Para reproducir los resultados, el código debe ejecutarse secuencialmente, considerando las dependencias entre las etapas de procesamiento, integración y análisis de los datos.


## Entorno computacional

Los procedimientos de procesamiento, análisis estadístico, modelamiento predictivo y generación de visualizaciones fueron implementados utilizando el lenguaje de programación R.

| Característica | Especificación |
|---|---|
| Lenguaje de programación | R |
| Versión de R | 4.5.1 |
| Fecha de lanzamiento | 13 de junio de 2025 |
| Sistema operativo | Windows 11 de 64 bits |
| Plataforma | x86_64-w64-mingw32/x64 |
| Biblioteca de ejecución | UCRT |
| Versión de LAPACK | 3.12.1 |
| Configuración regional | Español (Chile), UTF-8 |
| Zona horaria | America/Santiago |
| Semilla de reproducibilidad | 10403 |
| Horas cronológicas por SCT | 30 |
| Escenario principal | 17 semanas |
| Escenarios de sensibilidad | 15, 17 y 18 semanas |


### Versiones de los paquetes

Las siguientes tablas presentan las versiones de los principales paquetes utilizados en la investigación, de acuerdo con la Tabla A.25 del Anexo A.8 de la memoria.

#### Importación y procesamiento de datos

| Paquete | Versión |
|---|---|
| readxl | 1.5.0 |
| readr | 2.2.0 |
| dplyr | 1.2.1 |
| tidyr | 1.3.2 |
| tibble | 3.3.0 |
| stringr | 1.6.0 |
| stringi | 1.8.7 |
| lubridate | 1.9.5 |
| purrr | 1.1.0 |
| forcats | 1.0.1 |
| stringdist | 0.9.17 |

#### Análisis estadístico y diagnóstico

| Paquete | Versión |
|---|---|
| stats | 4.5.1 |
| boot | 1.3-31 |
| DescTools | 0.99.60 |
| effectsize | 1.0.3 |
| lme4 | 1.1-37 |
| glmmTMB | 1.1.15.2 |
| emmeans | 1.11.2-8 |
| car | 3.1-3 |
| lmtest | 0.9-40 |
| sandwich | 3.1-3 |
| cluster | 2.1.8.2 |
| lmerTest | 3.2-1 |
| pbkrtest | 0.5-5 |

#### Modelamiento predictivo

| Paquete | Versión |
|---|---|
| caret | 7.0-1 |
| glmnet | 5.0 |
| randomForest | 4.7-1.2 |
| ranger | 0.18.0 |
| pls | 2.9-0 |
| gbm | 2.3.1 |
| Cubist | 0.6.0 |
| kernlab | 0.9-33 |
| earth | 5.3.5 |
| e1071 | 1.7-17 |
| MASS | 7.3-65 |

#### Visualización y presentación de resultados

| Paquete | Versión |
|---|---|
| ggplot2 | 4.0.3 |
| corrplot | 0.95 |
| scales | 1.4.0 |
| xtable | 1.8-8 |
| RColorBrewer | 1.1-3 |

Las versiones indicadas corresponden al entorno computacional utilizado durante el desarrollo de la investigación. Se recomienda utilizar estas mismas versiones para reducir posibles diferencias derivadas de actualizaciones de los paquetes.

La sección 00 del código verifica la disponibilidad de los paquetes requeridos e instala aquellos que no se encuentran disponibles en el entorno local. Este procedimiento no garantiza por sí mismo la instalación de las versiones específicas documentadas anteriormente.

La información completa del entorno computacional y de los paquetes cargados puede consultarse mediante las siguientes instrucciones de R:

```r
R.version.string
sessionInfo()
```
