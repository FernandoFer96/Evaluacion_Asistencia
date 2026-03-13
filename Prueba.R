#0. PREPARACIONES
#Cargar librerías
library(readxl)
library(tidyverse)
library(stringr)

#cargar datos
setwd("C:/Users/Fernando/Desktop/Prueba/")
df <- read_excel("base.xlsx")


#1. Limpia la base de datos para obtener una lista de participantes únicos.

#Primero hacemos una función para limpiar texto, es decir quitar espacios extra y caracteres extraños

limpiar_texto <- function(texto) {
  texto %>%
    str_trim() %>%                                # elimina espacios al inicio y final
    str_to_upper() %>%                            # convierte a mayúsculas para que estén en el mismo formato
    str_replace_all("[^\\p{L}\\s]", "") %>%       # conserva solo letras, letras con acentos y espacios intermedios
    str_squish()                                  # elimina espacios dobles
}

#Ahora hacemos una función para limpiar los correos
limpiar_email <- function(email) {
  email %>%
    str_trim() %>%                                   # quita espacios inicio/fin
    str_to_lower() %>%                               # emails en minúsculas
    str_replace_all("\\s+", "") %>%                  # elimina espacios internos
    stringi::stri_trans_general("Latin-ASCII") %>%   # á->a, é->e, ñ->n, etc.
    str_replace_all("[^a-z0-9@._+-]", "")            # conserva solo caracteres válidos
}

#Ahora creamos una tabla limpia con las funciones que establecimos
datos_clean <- df %>%
  mutate(
    Nombre_clean         = limpiar_texto(Nombre),
    Primer_apellido_clean = limpiar_texto(`Primer apellido`),
    Segundo_apellido_clean = limpiar_texto(`Segundo apellido`),
    Email_clean = limpiar_email(Email),
    across(starts_with("asistencia"),                # selecciona todas las columnas que empiezan con "asistencia" así sí en un futuro se incorporan más sesiones las considera
           ~ ifelse(is.na(.) | . == "", 0, as.numeric(.))) #reemplaza NA o vacío por 0 y convierte a valor numérico
  )

#Revisamos si hay duplicados, usando el email limpio ocmo id
duplicados <- datos_clean %>% count(Email_clean) %>% filter(n > 1)

# 2. Determina la asistencia de cada participante a cada sesión, considerando que la asistencia en cualquiera de las cuatro bases es suficiente.
# Ahora consolidamos una lista única de participantes y determinamos la asistencia de cada participante

participantes_unicos <- datos_clean %>%
  group_by(Email_clean) %>%                         #Agrupamos por email limpio
  summarise(
    Nombre           = first(Nombre_clean),
    Primer_apellido  = first(Primer_apellido_clean),
    Segundo_apellido = first(Segundo_apellido_clean),
    across(starts_with("asistencia"), max, na.rm = TRUE), #Aquí para cada variable de asistencia se observa si alguna de las observaciones tiene asistencia (1) y se conserva ese valor, esto permite consolidar la información de distintas fuentes.
    .groups = "drop"
  )

# 3.Una vez que tengas la base con participantes únicos, crea una columna que contenga el nombre completo de los participantes en formato Title Case (capitalizando cada palabra) y sin acentos.

participantes_unicos <- participantes_unicos %>%
  mutate(
    nombre_completo_raw = paste(Nombre, Primer_apellido, Segundo_apellido, sep = " "), # primero unimos los nombres en una columna auxiliar
    nombre_completo = nombre_completo_raw %>%                                          # Pondremos los nombres en esta columna
      str_replace_all(c("á" = "a", "é" = "e", "í" = "i", "ó" = "o", "ú" = "u",          # Primero quitamos los acentos y diéresis, iba a usar "stringi::stri_trans_general("Latin-ASCII")" pero también borra las ñ entonces mejor a mano
        "Á" = "A", "É" = "E", "Í" = "I", "Ó" = "O", "Ú" = "U",
        "ü" = "u", "Ü" = "U" )) %>%
      str_to_lower() %>%                                                               # Quitamos los acentos
      str_to_title()                                                                   # Mayúscula en cada palabra
  ) %>%
  select(-nombre_completo_raw)                                                         # Eliminamos la columna auxiliar

# 4. Responde la siguiente pregunta: ¿qué participantes tuvieron el menor desempeño?

#agregamos una variable de total de asistencias
participantes_unicos <- participantes_unicos %>%
  mutate(
    total_asistencias = rowSums(across(starts_with("asistencia")), na.rm = TRUE)
  )

#buscamos el mínimos de asistencias, aquí es 0, pero podría no serlo si se incorporaran más sesiones o si cambiaran los datos
min_asistencia <- min(participantes_unicos$total_asistencias)

#filtramos a los participantes que tienen el mínimo, son 123
peor_desempeno <- participantes_unicos %>%
  filter(total_asistencias == min_asistencia) %>%
  select(nombre_completo, total_asistencias) %>%
  arrange(nombre_completo)

#exportamos la tabla a excel y no en csv porque sino se pierden las ñ de los nombres
writexl::write_xlsx(peor_desempeno, path = "peor_desempeno.xlsx")

##Adicional: representación gráfica de la evolución de la asistencia

asistencia_por_sesion <- participantes_unicos %>%
  summarise(
    across(starts_with("asistencia_ses"), 
           ~ sum(., na.rm = TRUE),
           .names = "total_{.col}")
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "sesion",
    values_to = "total_asistentes"
  ) %>%
  mutate(
    sesion_num = parse_number(sesion),
    sesion_label = paste("Sesión", sesion_num)
  ) %>%
  arrange(sesion_num)

ggplot(asistencia_por_sesion, 
       aes(x = sesion_num, 
           y = total_asistentes)) +
  geom_line(color = "steelblue", size = 1.5) +
  geom_point(color = "steelblue", size = 4) +
  geom_text(aes(label = total_asistentes), 
            vjust = -1, 
            size = 4.5, 
            fontface = "bold") +
  scale_x_continuous(breaks = 1:5, labels = paste("Sesión", 1:5)) +
  labs(
    title = "Evolución de la asistencia por sesión",
    subtitle = paste("Total de participantes", nrow(participantes_unicos)),
    x = "",
    y = "Número de asistentes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text = element_text(size = 12),
    axis.title.y = element_text(size = 12, face = "bold"),
    panel.grid.minor.x = element_blank()
  )

