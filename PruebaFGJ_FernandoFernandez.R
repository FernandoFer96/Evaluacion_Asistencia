##Se llaman las librerías
library(tidyverse)
library(lubridate)
library(janitor)
library(ggplot2)
library(writexl)

##se establece el directorio de trabajo
setwd("C:/Users/Fernando/Desktop/Prueba_FGJ")
data_path <-"datos/"

#se suben los archivos csv
carpetas <- read_csv(paste0(data_path, "carpetas_PT_uet.csv")) %>%
  clean_names()

flagrancias <- read_csv(paste0(data_path, "flagrancias_PT_uet.csv")) %>%
  clean_names()

ordenes <- read_csv(paste0(data_path, "ordenescumplimentadas_PT_uet.csv")) %>%
  clean_names()

victimas <- read_csv(paste0(data_path, "victimas_PT_uet.csv")) %>%
  clean_names()

#checamos como se ve cada base
glimpse(carpetas)
glimpse(flagrancias)
glimpse(ordenes)
glimpse(victimas)

###1. REPORTE GENERAL

#1.1 Realiza una línea de tendencia para los delitos de alto y bajo impacto, mes a mes, desde 2018 a la fecha

#agregamos una variable que se llame impacto con base en la categoría del delito, ya que la que viene no indica bien
carpetas <- carpetas %>%
  mutate(
    categoria_delito = str_trim(str_to_upper(categoria_delito)),
    impacto = case_when(
      categoria_delito == "DELITO DE BAJO IMPACTO" ~ "Bajo impacto",
      categoria_delito == "HECHO NO DELICTIVO"     ~ "No delictivo",
      TRUE                                        ~ "Alto impacto"
    )
  )

#vemos qué delitos pertenecen a qué impacto
carpetas %>%
  count(categoria_delito, impacto, sort = TRUE)

#preparamos la tabla para time-series con nuevas variables para año
carpetas_ts <- carpetas %>%
  mutate(
    fecha_inicio = as.Date(fecha_hecho, format = "%d/%m/%Y"),
    year = year(fecha_inicio),
    year_month = floor_date(fecha_hecho, unit = "month")
  ) %>%
  filter(
    !is.na(fecha_hecho),
    year >= 2018,
    impacto %in% c("Alto impacto", "Bajo impacto")
  )

#creamos una tabla para número de delitos por impacto, por año
delitos_mensuales <- carpetas_ts %>%
  group_by(year_month, impacto) %>%
  summarise(
    total_delitos = n(),
    .groups = "drop"
  )

#realizamos las líneas de tendencia;  
# se ponen al lado y no en el mismo plano para que se ven los cambios respecto al impacto del delito
ggplot(delitos_mensuales, aes(x = year_month, y = total_delitos)) +
  geom_line(color = "dodgerblue4", linewidth = 0.8) +
  geom_smooth(
    method = "loess",
    se = TRUE,
    color = "firebrick",
    linewidth = 1
  ) +
  facet_wrap(~ impacto, scales = "free_y") +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y"
  ) +
  labs(
    title = "Tendencia mensual de delitos por nivel de impacto",
    subtitle = "Carpetas de investigación de enero de 2018 a enero de 2025",
    x = "",
    y = "Número de delitos"
  ) +
  scale_y_continuous(
    labels = scales::comma
  ) +
  geom_vline(
    xintercept = as.numeric(seq.Date(
      from = as.Date("2019-01-01"),
      to = as.Date("2025-01-01"),
      by = "year"
    )),
    color = "grey",
    linewidth = 0.3,
    linetype = "dashed"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    plot.subtitle = element_text(
      hjust = 0.5,
      color = "gray30"
    ),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold"),
    strip.background = element_blank()
  )


#1.2 Realiza una gráfica de barras apiladas para mostrar el número y porcentaje por año de carpetas de alto impacto, bajo impacto y hechos no delictivos desde 2018 a la fecha.  

#creamos una tabla con carpetas por año y el porcentaje que representan en su año
carpetas_anual <- carpetas %>%
  mutate(
    fecha_inicio = as.Date(fecha_inicio, format = "%d/%m/%Y"),
    year = year(fecha_inicio)
  ) %>%
  filter(
    !is.na(fecha_inicio),
    year >= 2018
  ) %>%
  count(year, impacto) %>%
  group_by(year) %>%
  mutate(
    total_anual = sum(n),
    porcentaje = n / total_anual
  ) %>%
  ungroup()

#Creamos la gráfica de barras apiladas respecto al número de carpetas
ggplot(carpetas_anual, aes(x = factor(year), y = n, fill = impacto)) +
  geom_col() +
  scale_y_continuous(
    labels = scales::label_number(scale = 1)
  ) +
  scale_fill_manual(
    values = c(
      "Alto impacto"   = "firebrick",
      "Bajo impacto"   = "firebrick2",
      "No delictivo"   = "dodgerblue4"
    )
  ) +
  labs(
    title = "Carpetas de investigación por nivel de impacto",
    subtitle = "No. anual de carpetas de investigación de enero de 2018 a enero de 2025",
    x = "Año",
    y = "Número de carpetas",
    fill = "Nivel de impacto"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust =0, face = "bold"),
    plot.subtitle = element_text(hjust = 0),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

#Creamos la gráfica de barras apiladas respecto al porcentaje de carpetas que representan
ggplot(carpetas_anual, aes(x = factor(year), y = porcentaje, fill = impacto)) +
  geom_col() +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1)
  ) +
  scale_fill_manual(
    values = c(
      "Alto impacto"   = "firebrick",
      "Bajo impacto"   = "firebrick2",
      "No delictivo"   = "dodgerblue4"
    )
  ) +
  labs(
    title = "Distribución porcentual de carpetas por nivel de impacto",
    subtitle = "Composición anual de carpetas de investigación, 2018–presente",
    x = "Año",
    y = "Porcentaje",
    fill = "Nivel de impacto"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0, face = "bold"),
    plot.subtitle = element_text(hjust = 0),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom"
  )



#1.3 Con la información de incidencia delictiva elabora una tabla que muestre, para los delitos de alto impacto entre 2024 y 2025: 

#1.3.1 Número de carpetas iniciadas de estos delitos por año de inicio 

#filtramos para 2024, 2025 y alto impacto
carpetas_ai_2024_2025 <- carpetas %>%
  mutate(
    fecha_inicio = as.Date(fecha_inicio, format = "%d/%m/%Y"),
    year_inicio = year(fecha_inicio)
  ) %>%
  filter(
    impacto == "Alto impacto",
    year_inicio %in% c(2024, 2025)
  )

#hacemos la carpeta agrupando por año
carpetas_por_anio <- carpetas_ai_2024_2025 %>%
  count(year_inicio, name = "carpetas_iniciadas") %>%
  rename(year = year_inicio)


#1.3.2 Número de personas víctimas de las carpetas de investigación iniciadas por estos delitos por año de inicio 

#hacemos una tabla de víctimas por año (solo hay para 2024)
victimas_por_anio <- victimas %>%
  mutate(
    fecha_inicio = as.Date(fecha_inicio, format = "%d/%m/%Y"),
    year_inicio = year(fecha_inicio)
  ) %>%
  filter(
    year_inicio %in% c(2024, 2025)
  ) %>%
  inner_join(
    carpetas_ai %>% select(id_ci, year_inicio),
    by = c("id_ci", "year_inicio")
  ) %>%
  summarise(
    personas_victimas = n(),
    .by = year_inicio
  ) %>%
  rename(year = year_inicio)

victimas_por_anio


# 1.3.3 Número de personas detenidas en flagrancia para el total de estos delitos por año de inicio 

#Hacemos una tabla agrupando por año
flagrancias_por_anio <- flagrancias %>%
  inner_join(
    carpetas_ai_2024_2025 %>% select(id_ci, year_inicio),
    by = "id_ci"
  ) %>%
  summarise(
    personas_detenidas_flagrancia = n(),
    .by = year_inicio
  ) %>%
  rename(year = year_inicio)

flagrancias_por_anio


# 1.3.4 Número de ordenes de aprehensión cumplimentadas para el total de estos delitos por año de cumplimentación 

#Hacemos una tabla agrupando por año
ordenes_por_anio <- ordenes %>%
  mutate(
    fecha_cumplimiento = as.Date(fecha_cumplimiento, format = "%d/%m/%Y"),
    year = year(fecha_cumplimiento)
  ) %>%
  filter(
    year %in% c(2024, 2025)
  ) %>%
  inner_join(
    carpetas_ai %>% select(id_ci),
    by = "id_ci"
  ) %>%
  summarise(
    ordenes_cumplimentadas = n(),
    .by = year
  )

ordenes_por_anio

#pegamos las tablas por año
tabla_alto_impacto_2024_2025 <- carpetas_por_anio %>%
  left_join(victimas_por_anio, by = "year") %>%
  left_join(flagrancias_por_anio, by = "year") %>%
  left_join(ordenes_por_anio, by = "year") %>%
  arrange(year)

#llenamos los vacíos con 0
tabla_alto_impacto_2024_2025 <- tabla_alto_impacto_2024_2025 %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

#resultado final
tabla_alto_impacto_2024_2025

write_xlsx(tabla_alto_impacto_2024_2025, "tabla_alto_impacto_2024_2025.xlsx")


### 2. Relación de la información
#Para los delitos cometidos en la alcaldía Coyoacán entre 2018 y 2025:  

#2.1 ¿Cuántas personas fueron detenidas para cada uno de los delitos de alto impacto por los que se inició la carpeta?  

#primero creo el conjunto de carpetas de alto impacto
carpetas_ai <- carpetas %>%
  mutate(
    fecha_inicio = as.Date(fecha_inicio, format = "%d/%m/%Y"),
    year_inicio = year(fecha_inicio)
  ) %>%
  filter(
    impacto == "Alto impacto",
    year_inicio >= 2018
  )

#despues el subconjunto de carpetas de ai en Coyoacán, me quedo solo con las variables de interés
carpetas_ai_coyoacan <- carpetas_ai %>%
  filter(
    alcaldia_hecho== "COYOACAN",
  ) %>%
  select(
    id_ci,
    year_inicio,
    delito,
    alcaldia_hecho,
    categoria_delito
  )

#aquí hay que sumar el número de detenidos en flagrancia y los detenidos bajo ordenes

#contamos el número de detenidos  en flagrancia en coyoacán
detenidos_flagrancia_coyoacan <- flagrancias %>%
  inner_join(
    carpetas_ai_coyoacan,
    by = "id_ci"
  ) %>%
  summarise(
    personas_detenidas_flagrancia = n(),
    .by = delito.x
  )%>%
  rename(delito = delito.x) #lo renombro porque al juntarlas había 2 variables de delito x y y


#y el número de personas detenidas por ordenes en coyoacan
detenidos_ordenes_coyoacan <- ordenes %>%
  mutate(
    no_det = as.numeric(no_det)
  ) %>%
  inner_join(
    carpetas_ai_coyoacan,
    by = "id_ci"
  ) %>%
  summarise(
    personas_detenidas_ordenes = sum(no_det, na.rm = TRUE),
    .by = delito
  )

#ahora sumamos las dos
detenidos_total_coyoacan <- detenidos_flagrancia_coyoacan %>%
  full_join(
    detenidos_ordenes_coyoacan,
    by = "delito"
  ) %>%
  mutate(
    personas_detenidas_flagrancia = replace_na(personas_detenidas_flagrancia, 0),
    personas_detenidas_ordenes = replace_na(personas_detenidas_ordenes, 0),
    personas_detenidas_total =
      personas_detenidas_flagrancia + personas_detenidas_ordenes
  ) %>%
  arrange(desc(personas_detenidas_total))

#resultado final
detenidos_total_coyoacan

write_xlsx(detenidos_total_coyoacan, "detenidos_total_coyoacan.xlsx")

##2.2 ¿Qué proporción de las carpetas por delitos de alto impacto iniciaron con una persona detenida? Desagrega por delito y por año de inicio de carpetas. Presenta dos visualizaciones para mostrar esta información y comenta el resultado.
#creamos la tabla de las carpetas por flagrancias en coyoacan
carpetas_flagrancia_coyoacan <- flagrancias %>%
  inner_join(
    carpetas_ai_coyoacan,
    by = "id_ci"
  ) %>%
  select(id_ci) %>%
  distinct()

#creamos una tabla de todas las carpetas de alto impacto en coyoacán que indique si hubo flagrancia
carpetas_ai_coyoacan_flag <- carpetas_ai_coyoacan %>%
  mutate(
    inicio_con_detencion = id_ci %in% carpetas_flagrancia_coyoacan$id_ci
  )

#calculamos la proporción de los delitos desagregada por delito y por año
proporcion_inicio_detencion <- carpetas_ai_coyoacan_flag %>%
  summarise(
    total_carpetas = n(),
    carpetas_con_detencion = sum(inicio_con_detencion),
    proporcion = carpetas_con_detencion / total_carpetas,
    .by = c(year_inicio, delito)
  ) %>%
  arrange(year_inicio, delito)

proporcion_inicio_detencion
#Esto como tal es lo que se pidió, pero quedan demasiadas observaciones por año para cada delito
#por ello vamos a gradicar con las categorías de delito, que son más generales

#Se repite el proceso ahora con categorías
carpetas_flagrancia_coyoacan <- flagrancias %>%
  inner_join(
    carpetas_ai_coyoacan,
    by = "id_ci"
  ) %>%
  select(id_ci) %>%
  distinct()

carpetas_ai_coyoacan_flag <- carpetas_ai_coyoacan %>%
  mutate(
    inicio_con_detencion = id_ci %in% carpetas_flagrancia_coyoacan$id_ci
  )

#agregamos por año de inicio y por categoría del delito
proporcion_inicio_detencion_categoria <- carpetas_ai_coyoacan_flag %>%
  summarise(
    total_carpetas = n(),
    carpetas_con_detencion = sum(inicio_con_detencion),
    proporcion = carpetas_con_detencion / total_carpetas,
    .by = c(year_inicio, categoria_delito)
  ) %>%
  arrange(year_inicio, categoria_delito)

write_xlsx(proporcion_inicio_detencion_categoria,"proporcion_inicio_detencion_categoria.xlsx")

#gráfica 1
ggplot(proporcion_inicio_detencion_categoria,
       aes(x = factor(year_inicio),
           y = categoria_delito,
           fill = proporcion)) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = scales::percent(proporcion, accuracy = 1)),
    size = 3,
    color = "grey20"
  ) +
  scale_fill_gradient(
    low = "grey90",
    high = "steelblue",
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    title = "Proporción de carpetas de alto impacto que iniciaron con detención",
    subtitle = "Delitos cometidos en Coyoacán, por categoría y año de inicio",
    x = "",
    y = "",
    fill = "Proporción"
  ) +
  theme_minimal(base_size = 8) +
  theme(
    plot.title = element_text(hjust = 1, face = "bold", size=12),
    plot.subtitle = element_text(hjust = 1,size=12),
    axis.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )


#Gráfica 2
ggplot(proporcion_inicio_detencion_categoria,
       aes(x = year_inicio,
           y = proporcion)) +
  geom_line(linewidth = 1, color = "grey40") +
  geom_point(size = 2, color = "grey20") +
  facet_wrap(~ categoria_delito, scales = "fixed") +
  scale_y_continuous(
    limits = c(0, 0.12),
    labels = scales::percent_format(accuracy = 1)
  ) +
  scale_x_continuous(breaks = seq(2018, 2025, 1)) +
  labs(
    title = "Evolución del inicio de carpetas iniciadas con detención",
    subtitle = "Delitos de alto impacto cometidos en Coyoacán, por categoría",
    x = "Año de inicio de la carpeta",
    y = "Proporción de carpetas iniciadas con detención"
  ) +
  theme_minimal(base_size = 8) +
  theme(
    plot.title = element_text(hjust = 0, face = "bold",size =12),
    plot.subtitle = element_text(hjust = 0, size=12),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

#2.3 Para los delitos de alto impacto
#2.3.1 ¿Cuántos carpetas tuvieron órdenes cumplimentadas?

#limpiamos las fechas y ponemos númerico el número de detenidos
ordenes_limpio <- ordenes %>%
  mutate(
    fecha_cumplimiento = as.Date(fecha_cumplimiento, format = "%d/%m/%Y"),
    year_cumplimiento = year(fecha_cumplimiento),
    no_det = as.numeric(no_det)
  ) %>%
  filter(
    year_cumplimiento >= 2018
  )

#hacemos una tabla con las carpetas de alto impacto con ordenes en coyoacan
carpetas_ai_con_orden_coy <- carpetas_ai_coyoacan %>%
  inner_join(
    ordenes_limpio,
    by = "id_ci"
  ) %>%
  distinct(id_ci, .keep_all = TRUE)

#calculamos el total de carpetas
total_carpetas_ai_coy <- n_distinct(carpetas_ai_con_orden_coy$id_ci)

total_carpetas_ai_coy

#2.3.2 ¿Fueron por el mismo delito que por el que se inició la carpeta?

#comparamos los delitos y no son los mismos en todos, unas no se relacionan
comparacion_delito_coy <- carpetas_ai_con_orden_coy %>%
  select(
    id_ci,
    delito,
    categoria_delito,
    delito_ministerial,
  )
write_xlsx(comparacion_delito_coy, "comparacion_delito_coy.xlsx")

#2.4 Para los delitos de bajo impacto sin flagrancia en Coyoacán,

#hacemos una tabla con delitos de bajo impacto
carpetas_bi <- carpetas %>%
  mutate(
    fecha_inicio = as.Date(fecha_inicio, format = "%d/%m/%Y"),
    year_inicio = year(fecha_inicio)
  ) %>%
  filter(
    impacto == "Bajo impacto",
    year_inicio >= 2018
  ) %>%
  select(
    id_ci,
    year_inicio,
    alcaldia_hecho
  )

#hacemos una tabla de las carpetas con flagrancia
carpetas_con_flagrancia <- flagrancias %>%
  select(id_ci) %>%
  distinct()

#quitamos las carpetas con flagrancia y creamos una tabla sin flagrancia
carpetas_bi_sin_flag <- carpetas_bi %>%
  mutate(
    tiene_flagrancia = id_ci %in% carpetas_con_flagrancia$id_ci
  ) %>%
  filter(!tiene_flagrancia)

#2.4.1 ¿Cuántos tuvieron ordenes cumplimentadas? 

ordenes_cumplidas <- ordenes %>%
  filter(!is.na(fecha_cumplimiento)) %>%
  select(id_ci) %>%
  distinct()


#2.4.2 ¿Cómo es para el resto de las alcaldías?

#vemos cuales tienen ordenes y hacemos una variable que indique si fue en coyoacán o en cualquier otra alcaldía
bi_sin_flag_con_orden <- carpetas_bi_sin_flag %>%
  mutate(
    tiene_orden = id_ci %in% ordenes_cumplidas$id_ci,
    grupo = if_else(
      alcaldia_hecho == "COYOACAN",
      "Coyoacán",
      "Resto de alcaldías"
    )
  )

#comparamos
comparacion_bi_ordenes <- bi_sin_flag_con_orden %>%
  summarise(
    total_carpetas = n(),
    carpetas_con_orden = sum(tiene_orden),
    proporcion = carpetas_con_orden / total_carpetas,
    .by = grupo
  )


ggplot(comparacion_bi_ordenes,
       aes(x = grupo, y = proporcion, fill = grupo)) +
  geom_col(width = 0.6) +
  scale_fill_manual(
    values = c(
      "Coyoacán" = "dodgerblue4",
      "Resto de alcaldías" = "gray"
    )
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 0.01),
    limits = c(0, 0.001)
  ) +
  labs(
    title = "Carpetas de bajo impacto sin flagrancia con órdenes cumplimentadas",
    subtitle = "Comparación entre Coyoacán y el resto de las alcaldías",
    x = "",
    y = "Proporción de carpetas con orden"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "none"
  )


#comparamos ahora con  las alcaldías individuales
bi_orden_des <- carpetas_bi_sin_flag %>%
  mutate(
    tiene_orden = id_ci %in% ordenes_cumplidas$id_ci,
    grupo = case_when(
      alcaldia_hecho == "COYOACAN" ~ "Coyoacán",
      alcaldia_hecho == "XOCHIMILCO" ~ "Xochimilco",
      alcaldia_hecho == "AZCAPOTZALCO" ~ "Azcapotzalco",
      alcaldia_hecho == "TLAHUAC" ~ "Tláhuac",
      alcaldia_hecho == "TLALPAN" ~ "Tlalpan",
      alcaldia_hecho == "GUSTAVO A. MADERO" ~ "Gustavo A. Madero",
      alcaldia_hecho == "MIGUEL HIDALGO" ~ "Miguel Hidalgo",
      alcaldia_hecho == "VENUSTIANO CARRANZA" ~ "Venustiano Carranza",
      alcaldia_hecho == "LA MAGDALENA CONTRERAS" ~ "Magdalena Contreras",
      alcaldia_hecho == "MILPA ALTA" ~ "Milpa Alta",
      alcaldia_hecho == "ALVARO OBREGON" ~ "Álvaro Obregón",
      alcaldia_hecho == "BENITO JUAREZ" ~ "Benito Juárez",
      alcaldia_hecho == "CUAUHTEMOC" ~ "Cuauhtémoc",
      alcaldia_hecho == "IZTACALCO" ~ "Iztacalco",
      alcaldia_hecho == "IZTAPALAPA" ~ "Iztapalapa",
      alcaldia_hecho == "CUAJIMALPA DE MORELOS" ~ "Cuajimalpa",
      TRUE ~ "NA"
    )
  ) %>%
  filter(
    grupo != "NA",
  )

bi_ordens <- bi_orden_des %>%
  summarise(
    total_carpetas = n(),
    carpetas_con_orden = sum(tiene_orden),
    proporcion = carpetas_con_orden / total_carpetas,
    .by = grupo
  )%>%
  arrange(proporcion)
write_xlsx(bi_ordens, "bi_ordens.xlsx")

ggplot(bi_ordens, aes(x = reorder(grupo, proporcion), y = proporcion)) +
  geom_col(aes(fill = grupo == "Coyoacán"), width = 0.7) +
  geom_text(aes(label = scales::percent(proporcion, accuracy = 0.001)),
            hjust = -0.1, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("FALSE" = "dodgerblue4", "TRUE" = "firebrick")) +
  scale_y_continuous(labels = scales::percent,
                     expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Porcentaje de ordenes cumplimentadas para delitos de bajo impacto",
    subtitle = "Comparativa por alcaldía",
    x = "Alcaldía",
    y = "% de ordenes cumplimentadas respecto a delitos de bajo impacto"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
