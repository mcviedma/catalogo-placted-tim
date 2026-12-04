# Script: analisis_R_catalogo_placted.R
# Trabajo Final del Módulo de Actualización Técnica y Herramientas Digitales
# Prof. Romina de León
# Alumna Celeste Viedma

# Limpieza del entorno y chequeo de la carpeta de trabajo 
rm(list = ls()) 
getwd() 

# Definición del directorio de trabajo
setwd("C:/Users/mcvie/OneDrive/Documentos/Especializacion HD UNTREF/Modulo de actualizacion tecnica/Trabajo Integrador del Modulo/catalogo-placted-tim/")

# El primer paso sería instalar los paquetes, pero no es necesario porque ya los usé todos durante la cursada
# Cargar librerías 
library(tidyverse)
library(tidytext)
library(dplyr)
library(readr)
library(stringr)
library(ggplot2)

# En el ejercicio en clase, a continuación venía la preparación de los archivos de texto plano, 
# ahora bien, para mi caso me pareció más pertinente trabajar con la columna "descripción narrada"
# de mi dataset, tal y como hice con Voyant. Pero, aprovechando que ahora estoy en un entorno abierto,
# busqué cómo hacer para poder trabajar con el csv y aprovechar el resto de las columnas
# (porque en otra asignatura, Análisis Cuantitativo, vimos funciones que lo permitirían). 
# Para poder escribir el script adaptado a esta situación, consulté con Google Gemini y me indicó esto: 

# Carga del dataset 
datos <- read_delim("data/clean/catalogo_placted_openrefine.csv", delim = ",", show_col_types = FALSE)

# Ahora sí puedo hacer la tokenización de la columna que me interesa ("descripcion narrada")
# (para modificar este script también pedí asistencia a Gemini, 
# que me indicó dónde colocar el nombre de la columna porque yo no me daba cuenta)
palabras <- datos %>%
  unnest_tokens(palabra, `descripcion narrada`)

# Cargar y renombrar stopwords en español
stopwords1 <- get_stopwords("es")
stopwords1
stopwords1 <- stopwords1 %>%
  rename(palabra = word)
stopwords1

# Limpieza: eliminar stopwords y caracteres de ruido que también eliminé con Voyant
#  (excepto "a" y "no" porque veo que ya están en stopwords)
# Acá también le pregunté a Gemini si estaban bien antes de ejecutarlo y lo que hizo fue juntarme
# lo que habíamos visto como dos pasos separados (primero anti_join y después lo demás) en uno,
# además de juntar todas las palabras de filtro en un solo paréntesis 
palabras_limpias <- palabras %>%
  anti_join(stopwords1, by = "palabra") %>%
  mutate(palabra = str_remove_all(palabra, "\\d+")) %>%
  filter(nchar(palabra) > 2) %>%
  filter(!palabra %in% c("p", "e"))

# Calculo el promedio de palabras esta vez por fondo documental
# (para eso calculé que en vez de length tendría que dividir por la nrow anterior, 
# si entiendo bien las tablas que fui generando)
promedio_palabras_por_fondo <- nrow(palabras) / nrow(datos)
promedio_palabras_por_fondo
## acá me arrojó 112.3043 palabras en promedio

# Sigo con el cálculo de frecuencias, global y agrupando por fondo documental
# Cálculo de frecuencias absolutas, relativas y métrica exploratoria
palabras_frec_total <- palabras_limpias %>%
  count(palabra, sort = TRUE) %>%
  mutate(
    relativa = n / sum(n), # Frecuencia relativa
    tf_idf = relativa * log(nrow(palabras_limpias) / n) # Cálculo TF-IDF
  )
# Cálculo agrupado por fondo documental con la función group_by
frecuencia_por_fondo <- palabras_limpias %>%
  group_by(nombre_AFC) %>%
  count(palabra, sort = TRUE) %>%
  mutate(
    relativa = n / sum(n), # Frecuencia relativa dentro de cada fondo
    tf_idf = relativa * log(nrow(palabras_limpias) / n) # Cálculo TF-IDF
  ) %>%
  ungroup()

frecuencia_por_fondo

# Visualización gráfica con ggplot2 

# Gráfico 1: Distribución acumulada de palabras por fondo documental
grafico_por_fondo <- palabras_limpias %>%
  # La primera vez que hice el gráfico salía muy feo por la gran extensión de algunos nombres de los fondos.
  # Pedí ayuda a Gemini y me sugirió acortarlos con str_wrap y cambiar la orientación con reorder,
  # además de cambios en los tamaños:
  mutate(nombre_prolijo = str_wrap(nombre_AFC, width = 30)) %>%
  group_by(nombre_prolijo) %>%
  count(palabra, sort = TRUE) %>%
  ggplot() +
  geom_bar(aes(reorder(nombre_prolijo, n, FUN = sum),
               n, fill = palabra), # la variación de color es por palabras
           stat = 'identity', width = 0.7) + # indico el tamaño del gráfico
  theme(legend.position = "none") +
  theme(axis.text.y = element_text(size = 8)) +
  coord_flip() +
  labs(
    title = "Distribución de palabras por fondo documental",
    x = "Fondos, archivos y colecciones",
    y = "Número de palabras"
  )
# Mostrar en el panel Plots
grafico_por_fondo
# Guardar imagen en carpeta media/
ggsave("media/palabras_por_fondo_R.png", plot = grafico_por_fondo, width = 12, height = 14)

# Gráfico 2: Top de palabras más frecuentes 
grafico_top_palabras <- palabras_limpias %>%
  count(palabra, sort = TRUE) %>%
  top_n(12, n) %>% # Adaptación de filter(n > 750) al volumen del PLACTED
  mutate(palabra = reorder(palabra, n)) %>%
  ggplot(aes(x = palabra, y = n, fill = palabra)) +
  geom_bar(stat = "identity", width = 1) +
  theme_minimal() +
  theme(legend.position = "none") +
  ylab("Número de veces que aparecen") +
  xlab(NULL) +
  ggtitle("Palabras más frecuentes - Descripciones del catálogo digital PLACTED") +
  coord_flip()
# Mostrar en el panel Plots
grafico_top_palabras
# Guardar imagen en carpeta media/ (mismo nombre que el script original)
ggsave("media/frecuencias_R.png", plot = grafico_top_palabras, width = 8, height = 5)

# Ley de Zipf: relación rango/frecuencia 
# Partimos de la tabla de palabras sin limpiar
palabras_frecuencias <- palabras %>%
  count(palabra, sort = TRUE) %>%
  mutate(relativa = n / sum(n), # Frecuencia relativa
    tf_idf = relativa * log(nrow(palabras_limpias) / n) # Cálculo TF-IDF
  ) %>%
  mutate(Clasificacion = row_number()) 

palabras_frecuencias

# Gráfico de la Ley de Zipf 
grafico_zipf <- palabras_frecuencias %>%
  ggplot(aes(x = Clasificacion, y = relativa, color = n)) +
  geom_line(linewidth = 1.2, alpha = 0.8, show.legend = FALSE) + 
  scale_x_log10() +
  scale_y_log10() +
  scale_color_gradient(low = "lightblue", high = "lightpink") +
  labs(
    title = "Comprobación Ley de Zipf",
    x = "Clasificación",
    y = "Frecuencia Relativa"
  ) +
  theme_minimal()

# Mostrar en consola y guardar en media/
grafico_zipf
ggsave("media/ley_zipf.png", plot = grafico_zipf, width = 8, height = 5)

# Ley de Heaps: crecimiento del vocabulario por fondo
# De nuevo partimos de la tabla de palabras sin limpiar
crecimiento_vocabulario <- palabras %>%
  group_by(nombre_AFC) %>%
  mutate(total_palabras = row_number()) %>%
  mutate(vocabulario = cumsum(!duplicated(palabra))) %>%
  ungroup()

crecimiento_vocabulario

# Gráfico de la Ley de Heaps
grafico_heaps <- ggplot(crecimiento_vocabulario, 
                        aes(x = total_palabras, y = vocabulario, group = nombre_AFC)) +
  geom_line(color = "steelblue", linewidth = 0.7, alpha = 0.6) +
  labs(
    title = "Comprobación de la Ley de Heaps",
    x = "Total de palabras",
    y = "Vocabulario acumulado (palabras únicas)",
     ) +
  theme_minimal() 
  
# Mostrar en consola y guardar en media/
grafico_heaps
ggsave("media/ley_heaps.png", plot = grafico_heaps, width = 10, height = 6)
