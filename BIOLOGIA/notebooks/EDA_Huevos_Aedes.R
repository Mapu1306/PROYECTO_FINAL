#------------------------------------------------------------------------------#
#-- Selección de Variables                                                   --#
#-- Huevos Aedes - Analítica de Datos                                        --#
#------------------------------------------------------------------------------#

# 1. Librerías e importación ---------------------------------------------------
# Instalar solo los paquetes necesarios para este EDA.
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(ggplot2, naniar, corrplot, readxl, car)

# Ruta relativa para reproducibilidad en GitHub. Si no existe, elegir el Excel.
archivo <- "Consolidado_ambiental_nodos_Comuna_22_AD.xlsx"
if (!file.exists(archivo)) archivo <- file.choose()
datos <- readxl::read_excel(archivo)

#Visualización inicial de datos
dim(datos) #Cantidad de filas y columnas

#Nombre de las columnas
names(datos)

#Estructura y tipos de datos
str(datos)

# Primeras 6 filas 
head(datos)
#------------------------------------------------------------------------------#

# 2. Identificación de registros duplicados y estructura temporal
# Resultado original: 2873 filas, 49 columnas, 17 nodos; sin duplicados
# completos ni por nodo-semana. Periodo: 2023-06-26 a 2026-09-14.

# Cantidad de filas completamente duplicadas
sum(duplicated(datos))

# Duplicados por nodo y semana
sum(duplicated(datos[c("nodo", "inicio_semana")]))

# Cantidad de nodos registrados
length(unique(datos$nodo))

# Periodo de estudio
range(datos$inicio_semana, na.rm = TRUE)



# 3. Análisis de valores faltantes
# En la base original: 0.36% de celdas faltantes; 160 filas con al menos un NA.
# No se descartan columnas por NA: ninguna supera el 3%.
# No imputamos antes de seleccionar los predictores.

# Cantidad total de NA
sum(is.na(datos))

# Porcentaje total de NA
pct_miss(datos)

# Cantidad y porcentaje de NA por variable
resumen_na <- miss_var_summary(datos)

# Visualizar tabla de valores faltantes
 # La tabla se imprime en consola; View() es opcional en RStudio.

print(resumen_na, n = Inf)


# Variables que presentan valores faltantes
variables_na <- subset(resumen_na, n_miss > 0)
variables_na$pct_miss <- as.numeric(variables_na$pct_miss)


ggplot(variables_na,
       aes(x = reorder(variable, pct_miss),
           y = pct_miss)) +
  geom_col(fill = "#487A70") +
  geom_text(
    aes(label = sprintf("%.2f%%", as.numeric(pct_miss))),
    hjust = -0.2,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Porcentaje de datos faltantes por variable",
    subtitle = "Monitoreo ambiental - Comuna 22",
    x = NULL,
    y = "Datos faltantes (%)"
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 8))

# Distribución de valores faltantes
vis_miss(
  datos[, colSums(is.na(datos)) > 0]
) +
  labs(
    title = "Distribución de valores faltantes",
    subtitle = "Monitoreo ambiental - Comuna 22"
  ) +
  theme(
    axis.text.x = element_text(angle = 90, size = 8)
  )
#--
# Evaluación de observaciones completas e incompletas

table(complete.cases(datos))
#------------------------------------------------------------------------------#
#Antes de decidir qué hacer con los NA, vamos a conocer la distribución de
#nuestra variable principal "huevos_aedes".

# Estadística descriptiva de la variable respuesta

summary(datos$huevos_aedes)

# Distribución de la variable respuesta

ggplot(datos, aes(x = huevos_aedes)) +
  geom_histogram(
    bins = 50,
    fill = "#487A70",
    color = "white",
    na.rm = TRUE
  ) +
  labs(
    title = "Distribución de la abundancia de huevos de Aedes",
    x = "Cantidad de huevos",
    y = "Frecuencia"
  ) +
  theme_minimal()

#Desde el punto de vista biológico, estos valores elevados podrían representar
#periodos de mayor actividad reproductiva de Aedes, aunque todavía no conocemos 
#las condiciones asociadas a dichos registros.

#Decisión: conservaremos los valores extremos hasta comprobar si corresponden a
#errores o eventos biológicos reales.

# Porcentaje de registros con cero huevos

mean(datos$huevos_aedes == 0, na.rm = TRUE) * 100

#El 34,09 % de los conteos válidos corresponde a registros con cero huevos de
#Aedes.

# Evaluación de la dispersión de los conteos

c(
  media = mean(datos$huevos_aedes, na.rm = TRUE),
  varianza = var(datos$huevos_aedes, na.rm = TRUE)
)
#------------------------------------------------------------------------------#
# 5. Correlación de Spearman con la variable respuesta
# Se estudian 32 variables ambientales (26 actuales y 6 rezagadas).
# Se excluyen de este filtro los identificadores y los indicadores de cobertura.
# Spearman mide asociaciones monotónicas; no demuestra causalidad ni descarta
# relaciones no lineales. Los pares completos evitan imputar para este diagnóstico.
# Resultados preliminares sobre toda la base original, no validación independiente.
variables_ambientales <- c(names(datos)[8:33], names(datos)[43:48])

correlaciones <- cor(
  datos[, variables_ambientales],
  datos$huevos_aedes,
  method = "spearman",
  use = "pairwise.complete.obs"
)

# Ordenar las correlaciones de mayor a menor intensidad

print(
  correlaciones[order(abs(correlaciones[, 1]),
                      decreasing = TRUE), , drop = FALSE]
)

# Visualización de la correlación con la variable respuesta

cor_ordenada <- correlaciones[
  order(abs(correlaciones[, 1]), decreasing = TRUE),
  , drop = FALSE
]

colnames(cor_ordenada) <- "Huevos de Aedes"

# Mapa de calor de correlación con la variable respuesta

tabla_cor <- data.frame(
  variable = rownames(cor_ordenada),
  rho = as.numeric(cor_ordenada[, 1])
)

ggplot(tabla_cor, aes(
  x = "Huevos de Aedes",
  y = reorder(variable, abs(rho)),
  fill = rho
)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.3f", rho)),
            size = 3.5) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Spearman"
  ) +
  labs(
    title = "Correlación con la variable respuesta",
    x = NULL,
    y = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_text(size = 9)
  )
# Matriz de correlación entre variables explicativas

matriz_cor <- cor(
  datos[, variables_ambientales],
  method = "spearman",
  use = "pairwise.complete.obs"
)

corrplot(
  matriz_cor,
  method = "color",
  type = "upper",
  order = "hclust",
  tl.col = "black",
  tl.cex = 0.6,
  tl.srt = 45,
  diag = FALSE
)
#------------------------------------------------------------------------------#
# 6. Identificación de variables altamente correlacionadas
# |rho| >= 0.80 es un umbral exploratorio de redundancia, no una regla universal.
# Se encontraron 16 pares. Se priorizan asociación con huevos, relevancia
# biológica y parsimonia. PM2.5 y PM10 medios tienen rho=0.998; se conserva PM2.5.
# Los acumulados de lluvia se solapan; se prioriza el de dos semanas.
# La selección no prueba que las variables descartadas carezcan de valor predictivo.

pares <- which(
  abs(matriz_cor) >= 0.80 & upper.tri(matriz_cor),
  arr.ind = TRUE
)

variables_correlacionadas <- data.frame(
  Variable_1 = rownames(matriz_cor)[pares[, 1]],
  Variable_2 = colnames(matriz_cor)[pares[, 2]],
  Correlacion = round(matriz_cor[pares], 3)
)

print(variables_correlacionadas)

# Preselección de variables explicativas

variables_candidatas <- c(
  "precipitacion_2sem_previas",
  "dias_con_lluvia",
  "humedad_2sem_previas_pct",
  "ruido_medio_db",
  "pm25_2sem_previas",
  "pm25_media",
  "radiacion_media",
  "humedad_media_pct",
  "temperatura_min_c",
  "temperatura_media_c"
)

corrplot(
  matriz_cor[variables_candidatas, variables_candidatas],
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.cex = 0.8,
  tl.srt = 45,
  diag = FALSE
)

#------------------------------------------------------------------------------#
# 7. Evaluación de multicolinealidad
# Se retira temperatura_media_c por su asociación con humedad_media_pct
# (rho=-0.844) y su baja asociación marginal con los huevos (rho=-0.015).
# Se conserva temperatura_min_c por su interés biológico.

variables_candidatas <- setdiff(
  variables_candidatas,
  "temperatura_media_c"
)

# Modelo auxiliar para calcular el VIF
modelo_vif <- lm(
  huevos_aedes ~ .,
  data = datos[, c("huevos_aedes", variables_candidatas)],
  na.action = na.omit
)

# Cálculo del VIF
vif_resultados <- car::vif(modelo_vif)
print(vif_resultados)
# Todos los VIF observados fueron inferiores a 5 (1.04 a 3.51).
# Es un diagnóstico lineal preliminar sobre casos completos, no una prueba
# de capacidad predictiva. Los valores inválidos pueden afectar este resultado.
#------------------------------------------------------------------------------#
# 8. Selección exploratoria de nueve predictores ------------------------------
# Justificaciones (rho y VIF observados en el EDA original):
# 1. precipitacion_2sem_previas: rho=0.474, VIF=1.36. Mayor asociación;
#    la lluvia acumulada podría favorecer criaderos con efectos rezagados.
# 2. dias_con_lluvia: rho=0.218, VIF=1.79. Frecuencia de lluvia actual;
#    complementa el acumulado anterior y reduce redundancia con intervalos.
# 3. humedad_2sem_previas_pct: rho=0.137, VIF=2.80. Condiciones previas
#    potencialmente relacionadas con supervivencia y actividad de adultos.
# 4. ruido_medio_db: rho=0.134, VIF=1.04. Indicador exploratorio del entorno;
#    no se interpreta como causa biológica de la abundancia de huevos.
# 5. pm25_2sem_previas: rho=-0.115, VIF=2.67. Exposición ambiental previa;
#    asociación exploratoria, no evidencia de efecto causal.
# 6. pm25_media: rho=-0.103, VIF=2.66. Material particulado actual;
#    se prefiere a PM10 por redundancia casi perfecta.
# 7. radiacion_media: rho=-0.094, VIF=1.16. Aproximación a condiciones
#    de exposición solar; se prioriza frente a UV media por redundancia.
# 8. humedad_media_pct: rho=0.083, VIF=3.51. Condiciones de humedad actual;
#    se conserva por relevancia biológica y VIF inferior al umbral de 5.
# 9. temperatura_min_c: rho=0.075, VIF=1.36. Condiciones térmicas mínimas;
#    posible relevancia para desarrollo y supervivencia del mosquito.
# No se exige correlación marginal alta a todas las variables. La utilidad
# predictiva se debe comprobar en entrenamiento con validación temporal/espacial.
# Nodo y fecha se conservan como identificadores, no predictores automáticos.
# Las variables de semana actual solo se pueden usar si están disponibles
# al momento de la predicción; para pronosticar antes de la semana, usar rezagos.

# Creación de la base de datos seleccionada

datos_seleccionados <- datos[, c(
  "nodo",
  "inicio_semana",
  variables_candidatas,
  "huevos_aedes"
)]

dim(datos_seleccionados)


# 9. Diagnóstico final de NA y exportación -------------------------------------
# Mantener los 2873 registros originales; no imputar ni eliminar filas aquí.
# El CSV contiene exactamente las 12 columnas seleccionadas, con NA en blanco.
# Los 72 NA de huevos_aedes no deben convertirse a cero ni imputarse como etiquetas.
# En Python se excluirán de entrenamiento/evaluación supervisada.
# ADVERTENCIA: temperatura_min_c contiene cinco valores >50 °C (nodo 15).
# Hay también una semana con temperatura mínima plausible pero sensor anómalo.
# Se conservan los valores originales en esta exportación de selección, no en
# una base certificada como limpia. Revisar esos seis registros antes del modelo;
# no se aplica un umbral general de cobertura sin justificación.
# La selección usa toda la base: para evaluar sin fuga, repetir/confirmar la
# selección dentro del entrenamiento y reservar datos no usados en esta elección
# cuando sea posible. Ajustar imputación exclusivamente con entrenamiento.

resumen_final <- data.frame(
  variable = variables_candidatas,
  spearman = as.numeric(correlaciones[variables_candidatas, 1]),
  VIF = as.numeric(vif_resultados[variables_candidatas]),
  NA_cantidad = colSums(is.na(datos_seleccionados[, variables_candidatas])),
  NA_porcentaje = 100 * colMeans(is.na(datos_seleccionados[, variables_candidatas])),
  row.names = NULL
)
print(resumen_final)
print(colSums(is.na(datos_seleccionados)))

# Exportar fecha ISO sin hora para una lectura sencilla en Python.
datos_exportar <- datos_seleccionados
datos_exportar$inicio_semana <- as.Date(datos_exportar$inicio_semana, tz = "UTC")
write.csv(datos_exportar, "Aedes_variables_seleccionadas.csv",
          row.names = FALSE, na = "", fileEncoding = "UTF-8")
