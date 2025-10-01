library(readxl)
library(ggplot2)
library(dplyr)
library(stringr)
library(forcats)
library(tidyr)

# Cargar base de datos
FEDU <- read_excel("C:/Users/INVENTARIO PROYECTOS FEDU final LIMPIEZA.xlsx")

# Exploración inicial
str(FEDU)
summary(FEDU)
colSums(is.na(FEDU))

# Conversión de variables
FEDU$NUMERO <- as.numeric(FEDU$NUMERO)
FEDU$FACULTAD <- as.factor(FEDU$FACULTAD)
FEDU$EEPP <- as.factor(FEDU$EEPP)
FEDU$TIPO <- as.factor(FEDU$TIPO)
FEDU$AÑO <- as.factor(FEDU$AÑO)
FEDU$AREA <- as.factor(FEDU$AREA)
FEDU$`LINEA DE INVESTIGACION` <- as.factor(FEDU$`LINEA DE INVESTIGACION`)
FEDU$`METODOLOGIA UTILIZADA` <- as.factor(FEDU$`METODOLOGIA UTILIZADA`)
FEDU$`TIPO DE INVESTIGACION` <- as.factor(FEDU$`TIPO DE INVESTIGACION`)
FEDU$`USO DE DATA` <- as.factor(FEDU$`USO DE DATA`)

# NRO TOTAL DE PROYECTOS
max(FEDU$NUMERO)


## 1. TABLA RESUMEN POR ESCUELA PROFESIONAL (EEPP) ####
tabla_eepp <- FEDU %>%
  count(EEPP) %>%
  rename(Escuela_Profesional = EEPP, Conteo = n) %>%
  mutate(Porcentaje = round((Conteo / sum(Conteo)) * 100, 2)) %>%
  arrange(desc(Conteo))
tabla_eepp
# Visualización: barra por EEPP
ggplot(tabla_eepp, aes(x = fct_reorder(Escuela_Profesional, Conteo), y = Conteo)) +
  geom_bar(stat = "identity", fill = "grey") +
  labs(title = "Proyectos FEDU por Escuela Profesional",
       x = "Escuela Profesional", y = "Número de proyectos") +
  theme_minimal() +
  coord_flip()




## adicionales ####
##EVOLUCION NOMBRE DE LA FACULTAD
# NRO TOTAL DE PROYECTOS POR FACULTAD
summary(FEDU$FACULTAD)
# PROYECTOS POR FACULTAD Y BIENIO
table(FEDU$FACULTAD, FEDU$AÑO)
freq1 <- as.data.frame(table(FEDU$FACULTAD, FEDU$AÑO))
colnames(freq1) <- c("Facultad", "Año", "Proyectos")
ggplot(freq1, aes(x=Año, y=Proyectos, fill=Facultad))+geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Número de Proyectos por Facultad y Año",
       x = "Año", y = "Número de Proyectos") +
  theme_minimal()+
  theme(legend.position = "bottom")

## PROYECTOS POR TIPO DE INVESTIGACION
summary(FEDU$`TIPO DE INVESTIGACION`)




## 2. DISTRIBUCIÓN TEMPORAL DE PROYECTOS POR AÑO ####
tabla_anual <- FEDU %>%
  count(AÑO, name = "Proyectos") %>%
  arrange(AÑO)

ggplot(tabla_anual, aes(x = AÑO, y = Proyectos)) +
  geom_line(group = 1, color = "grey") +
  geom_point(color = "black") +
  labs(title = "Evolución de proyectos FEDU por bienio",
       x = "Bienio", y = "Cantidad de proyectos") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Agrupar por AÑO y EEPP
tabla_anual_eepp <- FEDU %>%
  count(AÑO, EEPP, name = "Proyectos") %>%
  arrange(AÑO)

# Gráfico de líneas con color por EEPP
ggplot(tabla_anual_eepp, aes(x = AÑO, y = Proyectos, color = EEPP, group = EEPP)) +
  geom_line() +
  geom_point() +
  labs(title = "Evolución de proyectos FEDU por Escuela Profesional y Bienio",
       x = "Bienio", y = "Cantidad de proyectos", color = "Escuela Profesional") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")





## 3. USO DE DATA SEGÚN EEPP####
tabla_data_eepp <- table(FEDU$EEPP, FEDU$`USO DE DATA`)
print(tabla_data_eepp)

# Gráfico
df_data_area <- as.data.frame(tabla_data_eepp)
colnames(df_data_area) <- c("Escuela_Profesional", "Uso de data", "Frecuencia")

ggplot(df_data_area, aes(x = Escuela_Profesional, y = Frecuencia, fill = `Uso de data`)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Uso de data por Escuela Profesional",
       x = "Escuela Profesional", y = "Frecuencia") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





## 4. TIPO DE INVESTIGACIÓN SEGÚN ESCUELA PROFESIONAL####
tabla_tipo_eepp <- table(FEDU$EEPP, FEDU$`TIPO DE INVESTIGACION`)
tabla_tipo_eepp 
df_tipo_eepp <- as.data.frame(tabla_tipo_eepp)
colnames(df_tipo_eepp) <- c("EEPP", "Tipo_investigacion", "Frecuencia")

ggplot(df_tipo_eepp, aes(x = EEPP, y = Frecuencia, fill = Tipo_investigacion)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Tipo de investigación por Escuela Profesional",
       x = "Escuela Profesional", y = "Frecuencia") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right",
        legend.key.size = unit(0.2, "cm"),  # Tamaño de los simbolos
        legend.text = element_text(size = 8)) +  # Tamaño del texto
  scale_fill_discrete(name = "Tipo de Investigación")




## 5. INVESTIGADOR CON MAYOR PARTICIPACIÓN####
# Normalizar nombres (quitar abreviaturas)
FEDU$`INVESTIGADOR_RESPONSABLE` <- toupper(FEDU$`INVESTIGADOR_RESPONSABLE`)
FEDU$`INVESTIGADOR_RESPONSABLE` <- str_remove_all(FEDU$`INVESTIGADOR_RESPONSABLE`,
                                                  paste(c("LIC\\.", "DR\\.", "DRA\\.", "ING\\.", "QCO\\.", "BR\\.", "MATH\\.", 
                                                          "MGT\\.", "MSC\\.", "EST\\.", "MCS\\.", "A\\.", "Q\\.","QUIM\\."), collapse = "|"))
# Contar frecuencia
tabla_investigadores <- FEDU %>%
  count(`INVESTIGADOR_RESPONSABLE`, name = "Proyectos") %>%
  arrange(desc(Proyectos)) %>%
  slice(1:10)
print(tabla_investigadores)

# Gráfico
ggplot(tabla_investigadores, aes(x = reorder(`INVESTIGADOR_RESPONSABLE`, Proyectos), y = Proyectos)) +
  geom_bar(stat = "identity", fill = "orange") +
  coord_flip() +
  labs(title = "Top 10 investigadores con más proyectos FEDU",
       x = "Investigador", y = "Número de proyectos") +
  theme_minimal()

##############por eepp
FEDU$INVESTIGADOR_RESPONSABLE <- toupper(FEDU$INVESTIGADOR_RESPONSABLE)
FEDU$INVESTIGADOR_RESPONSABLE <- str_remove_all(
  FEDU$INVESTIGADOR_RESPONSABLE,
  paste(c("LIC\\.", "DR\\.", "DRA\\.", "ING\\.", "QCO\\.", "BR\\.", "MATH\\.",
          "MGT\\.", "MSC\\.", "EST\\.", "MCS\\.", "A\\.", "Q\\.", "QUIM\\.", "BLG\\", "BLGO\\.",
          "M. CS. BLGO\\.", "QUIM\\.", "M. CS\\."), collapse = "|")
)
FEDU$ESCUELA_PROFESIONAL <- FEDU$EEPP
top_por_eepp <- FEDU %>%
  group_by(ESCUELA_PROFESIONAL, INVESTIGADOR_RESPONSABLE) %>%
  summarise(Proyectos = n(), .groups = "drop") %>%
  arrange(ESCUELA_PROFESIONAL, desc(Proyectos)) %>%
  group_by(ESCUELA_PROFESIONAL) %>%
  slice_max(order_by = Proyectos, n = 1) %>%
  ungroup()

ggplot(top_por_eepp, aes(x = reorder(INVESTIGADOR_RESPONSABLE, Proyectos), y = Proyectos, fill = ESCUELA_PROFESIONAL)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Investigador con mayor participación por Escuela Profesional",
    x = "Investigador responsable", y = "Número de proyectos"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")




## 6. CO INVESTIGADORES Y ESTUDIANTES####
titles <- c("LIC\\.", "DR\\.", "DRA\\.", "ING\\.", "QCO\\.", "BR\\.", "MATH\\.", 
            "MGT\\.", "MSC\\.", "EST\\.", "MCS\\.", "A\\.", "Q\\.", "QUIM\\." )

for (i in 1:8) {  
  col_name <- paste("INVESTIGADOR", i)
  FEDU[[col_name]] <- toupper(FEDU[[col_name]])  
  FEDU[[col_name]] <- str_remove_all(FEDU[[col_name]], paste(titles, collapse = "|"))
}
for (i in 1:6) {  
  col_name <- paste("COLABORADOR", i)
  FEDU[[col_name]] <- toupper(FEDU[[col_name]])  
  FEDU[[col_name]] <- str_remove_all(FEDU[[col_name]], paste(titles, collapse = "|"))
}
for (i in 1:4) {  
  col_name <- paste("ESTUDIANTE", i)
  FEDU[[col_name]] <- toupper(FEDU[[col_name]])  
  FEDU[[col_name]] <- str_remove_all(FEDU[[col_name]], paste(titles, collapse = "|"))
}
########################## Coinvestigadores

# Tabla
tabla_coinvestigadores <- FEDU %>%
  select(starts_with("INVESTIGADOR ")) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Nombre") %>%
  filter(!is.na(Nombre) & Nombre != "") %>%
  count(Nombre, name = "Proyectos") %>%
  arrange(desc(Proyectos)) %>%
  slice(1:10)
tabla_coinvestigadores
# Gráfico
ggplot(tabla_coinvestigadores, aes(x = reorder(Nombre, Proyectos), y = Proyectos)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Frecuencia de Coinvestigadores",
       x = "Nombre", y = "Número de Proyectos") +
  theme_minimal()
########################## Colaboradores

# Tabla
tabla_colaboradores <- FEDU %>%
  select(starts_with("COLABORADOR ")) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Nombre") %>%
  filter(!is.na(Nombre) & Nombre != "") %>%
  count(Nombre, name = "Proyectos") %>%
  arrange(desc(Proyectos)) %>%
  slice(1:10)
tabla_colaboradores
# Gráfico
ggplot(tabla_colaboradores, aes(x = reorder(Nombre, Proyectos), y = Proyectos)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Frecuencia de Colaboradores",
       x = "Nombre", y = "Número de Proyectos") +
  theme_minimal()

########################## ESTUDIANTES

# Tabla
tabla_estudiantes <- FEDU %>%
  select(starts_with("ESTUDIANTE ")) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Nombre") %>%
  filter(!is.na(Nombre) & Nombre != "") %>%
  count(Nombre, name = "Proyectos") %>%
  arrange(desc(Proyectos)) %>%
  slice(1:10)
tabla_estudiantes
# Gráfico
ggplot(tabla_estudiantes, aes(x = reorder(Nombre, Proyectos), y = Proyectos)) +
  geom_bar(stat = "identity", fill = "grey") +
  coord_flip() +
  labs(title = "Frecuencia de Estudiantes",
       x = "Nombre", y = "Número de Proyectos") +
  theme_minimal()





## 7. PRUEBAS ESTADÍSTICAS (Chi-cuadrado)####
chisq.test(table(FEDU$`USO DE DATA`, FEDU$AREA))
chisq.test(table(FEDU$`USO DE DATA`, FEDU$EEPP))#juntar fm y m

chisq.test(table(FEDU$`TIPO DE INVESTIGACION`, FEDU$EEPP))


########################################################################3
library(tidyverse)
library(tidytext)
library(textclean)
library(stopwords)
attach(FEDU)
## -----------------------------------------------------------
## PASO 1: Función mejorada de preprocesamiento de texto
## -----------------------------------------------------------
preprocesar_texto <- function(texto) {
  # Manejo de valores NA o vacíos
  if(is.na(texto) || texto == "" || length(texto) == 0) return(NA_character_)
  
  # Conversión a caracter por si acaso
  texto <- as.character(texto)
  
  # Procesamiento del texto
  texto <- tolower(texto)
  texto <- replace_non_ascii(texto)
  texto <- str_replace_all(texto, "[[:punct:]]", " ")
  texto <- str_replace_all(texto, "\\s+", " ")
  texto <- str_trim(texto)
  
  # Verificar si quedó vacío después de limpiar
  if(texto == "") return(NA_character_)
  
  return(texto)
}

## -----------------------------------------------------------
## PASO 2: Función para extraer palabras clave con manejo de NA
## -----------------------------------------------------------
extraer_palabras_clave <- function(texto) {
  # Manejo de casos NA/vacíos
  if(is.na(texto) || texto == "") return(character(0))
  
  # Tokenización
  palabras <- unlist(strsplit(texto, " "))
  
  # Filtrado
  palabras <- palabras[nchar(palabras) > 2]  # Palabras de más de 2 caracteres
  palabras <- palabras[!palabras %in% stopwords("es", source = "snowball")]
  palabras <- unique(palabras)
  
  return(palabras)
}

## -----------------------------------------------------------
## PASO 3: Función principal de análisis con nombres con espacios
## -----------------------------------------------------------
analizar_titulos_unesco <- function(datos) {
  # Verificar que existan las columnas necesarias con sus nombres exactos
  columnas_necesarias <- c("TITULO INVESTIGACION", "CARRERA", "AREA", "LINEAS UNESCO")
  columnas_faltantes <- setdiff(columnas_necesarias, names(datos))
  
  if(length(columnas_faltantes) > 0) {
    stop(paste("Columnas faltantes:", paste(columnas_faltantes, collapse = ", ")))
  }
  
  # Preprocesamiento con manejo de diferentes dimensiones
  datos_limpios <- datos %>%
    # Convertir todas las columnas relevantes a caracter
    mutate(
      `TITULO INVESTIGACION` = as.character(`TITULO INVESTIGACION`),
      CARRERA = as.character(CARRERA),
      AREA = as.character(AREA),
      `LINEAS UNESCO` = as.character(`LINEAS UNESCO`)
    ) %>%
    # Filtrar filas con datos esenciales completos
    filter(
      !is.na(`TITULO INVESTIGACION`),
      !is.na(AREA),
      `TITULO INVESTIGACION` != "",
      AREA != ""
    ) %>%
    # Preprocesar texto
    mutate(
      titulo_limpio = map_chr(`TITULO INVESTIGACION`, preprocesar_texto),
      area_limpia = map_chr(AREA, preprocesar_texto),
      carrera_limpia = map_chr(CARRERA, ~ifelse(is.na(.) || . == "", NA_character_, preprocesar_texto(.))),
      linea_unesco_limpia = map_chr(`LINEAS UNESCO`, ~ifelse(is.na(.) || . == "", NA_character_, preprocesar_texto(.)))
    ) %>%
    # Eliminar filas sin título o área válida
    filter(!is.na(titulo_limpio), !is.na(area_limpia))
  
  # Proceso de análisis por grupos
  resultados <- datos_limpios %>%
    group_by(area_limpia, carrera_limpia) %>%
    group_modify(~ {
      # Obtener líneas UNESCO únicas para este grupo (excluyendo NA)
      lineas_grupo <- unique(na.omit(.x$linea_unesco_limpia))
      
      # Si no hay líneas UNESCO, retornar los datos originales
      if(length(lineas_grupo) == 0) return(.x)
      
      # Analizar cada título
      analisis <- .x %>%
        mutate(
          palabras_titulo = map(titulo_limpio, extraer_palabras_clave),
          linea_recomendada = NA_character_,
          puntuacion_coincidencia = 0
        )
      
      # Solo proceder si hay líneas UNESCO disponibles
      if(length(lineas_grupo) > 0) {
        for(i in 1:nrow(analisis)) {
          palabras_tit <- analisis$palabras_titulo[[i]]
          if(length(palabras_tit) == 0) next
          
          # Calcular coincidencias con cada línea UNESCO
          coincidencias <- sapply(lineas_grupo, function(linea) {
            palabras_linea <- extraer_palabras_clave(linea)
            if(length(palabras_linea) == 0) return(0)
            sum(palabras_tit %in% palabras_linea) / length(palabras_linea)
          })
          
          # Seleccionar la mejor coincidencia
          if(any(coincidencias > 0)) {
            mejor_idx <- which.max(coincidencias)
            analisis$linea_recomendada[i] <- lineas_grupo[mejor_idx]
            analisis$puntuacion_coincidencia[i] <- coincidencias[mejor_idx]
          }
        }
      }
      
      analisis
    }) %>%
    ungroup() %>%
    # Seleccionar y ordenar columnas relevantes
    select(
      `Título original` = `TITULO INVESTIGACION`,
      `Carrera original` = CARRERA,
      `Área original` = AREA,
      `Línea UNESCO original` = `LINEAS UNESCO`,
      `Línea recomendada` = linea_recomendada,
      `Puntuación` = puntuacion_coincidencia,
      everything()
    ) %>%
    arrange(`Área original`, `Carrera original`, desc(`Puntuación`))
  
  return(resultados)
}

## -----------------------------------------------------------
## PASO 4: Ejecución del análisis y visualización de resultados
## -----------------------------------------------------------

# Ejecutar el análisis
resultados_analisis <- analizar_titulos_unesco(FEDU)

# Ver los primeros resultados
head(resultados_analisis, 10)

# Resumen estadístico de las puntuaciones
summary(resultados_analisis$`Puntuación`)

# Guardar resultados (opcional)
write_csv(resultados_analisis, "resultados_analisis_titulos_unesco.csv")

## -----------------------------------------------------------
## PASO 5: Visualización de resultados (opcional)
## -----------------------------------------------------------

# Gráfico de distribución de puntuaciones
ggplot(resultados_analisis, aes(x = `Puntuación`)) +
  geom_histogram(binwidth = 0.05, fill = "blue", alpha = 0.7) +
  labs(title = "Distribución de Puntuaciones de Coincidencia",
       x = "Puntuación de Coincidencia",
       y = "Frecuencia") +
  theme_minimal()

# Top 10 mejores coincidencias
top_10 <- resultados_analisis %>%
  filter(`Puntuación` > 0) %>%
  slice_max(`Puntuación`, n = 10)

View(top_10)