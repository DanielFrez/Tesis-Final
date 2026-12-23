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
| 08.1–08.4 | Comparación de escenarios de 17, 18, 20 y 22 semanas, estimación de estadísticos descriptivos, intervalos de confianza y proporciones de discrepancias. |
| 08.5–08.8 | Análisis complementarios según la cobertura temporal de la bitácora y la utilización de un denominador alternativo para el cálculo de horas semanales. |
| 08.9–08.13 | Preparación, ajuste y diagnóstico de modelos mixtos para los análisis de sensibilidad complementarios. |
| 08.14–08.16 | Selección definitiva de las estructuras de efectos aleatorios, consolidación de resultados y verificación de los modelos seleccionados. |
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
| 11.6–11.8 | Análisis descriptivo de la variabilidad de Encuesta–SCT y evaluación de su relación con las características estructurales de la carga académica. |
| 11.9–11.13 | Evaluación exploratoria de posibles agrupamientos mediante PAM, silueta y estadístico Gap, junto con la descripción de los indicadores individuales de Bitácora–SCT. |
| 11.14–11.19 | Integración de características individuales y evaluación de sus asociaciones con los indicadores de discrepancia. |
| 11.20–11.24 | Modelos de asociaciones perceptivas ajustadas por características estructurales, diagnóstico y análisis de sensibilidad mediante errores estándar robustos HC3 y exclusión sucesiva de observaciones. |
| 11.25–11.28 | Construcción y exportación de los gráficos de variabilidad y del estadístico Gap. |
| 12. Análisis descriptivo de las discrepancias por asignatura | Construcción de los estadísticos descriptivos de las discrepancias Encuesta–SCT y Bitácora–SCT según asignatura. |

El código debe ejecutarse secuencialmente desde la carpeta raíz del repositorio, debido a las dependencias existentes entre las etapas de procesamiento y análisis.