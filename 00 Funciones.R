#Funciones ----

# Carga de Datos
carga_csv <- function(x,y){
  df <- read.csv(x$archivo)
  df$estacion <- x$estacion
  return(df)
}

# Promedio energético
db_mean <- function(x,na.rm=TRUE) {
  x <- 10*log10(mean(10^(x/10),na.rm=na.rm))
  return(x)
}
# Suma energética
db_sum <- function(x,na.rm=TRUE) {
  x <- 10*log10(sum(10^(x/10),na.rm=na.rm))
  return(x)
}

# sump: summarise y porcentaje
# Función para conteo simple de grupos
# Se puede usar luego de un group_by() para obtener
# los grupos y porcentajes de esa agrupacion
sump <- function(x,m=1){
  x %>% 
    summarise(n = n()) %>% 
    #mutate(p = set_units(round(n/sum(n)*100,1),"%")) %>% 
    mutate(p = round(n/sum(n)*m,3)) ->
    x
  if(m==100){
    x %>% 
      mutate(p = round(units::set_units(p,"%"),1))->
      x
  }
  return(x)}

# Función para resumir el Ld+Ln de manera general es una integración de datos
# Ej. 1 mes, 1 semestre, etc.
CALC_Ld_Ln <- function(x){
  return(x %>% 
           summarise(Ld_10 = quantile(Ld, 0.9, na.rm = T),
                     Ld_90 = quantile(Ld, 0.1, na.rm = T),
                     Ld_prom = mean(Ld, na.rm = T),
                     Ld_min = min(Ld, na.rm = T),
                     Ld_max = max(Ld, na.rm = T),
                     Ld_sd = sd(Ld, na.rm = T),
                     
                     
                     Ln_10 = quantile(Ln, 0.9, na.rm = T),
                     Ln_90 = quantile(Ln, 0.1, na.rm = T),
                     Ln_prom = mean(Ln, na.rm = T),
                     Ln_min = min(Ln, na.rm = T),
                     Ln_max = max(Ln, na.rm = T),
                     Ln_sd = sd(Ln, na.rm = T),
                     
                     Ldn_10 = quantile(Ldn, 0.9, na.rm = T),
                     Ldn_90 = quantile(Ldn, 0.1, na.rm = T),
                     Ldn_prom = mean(Ldn, na.rm = T),
                     Ldn_min = min(Ldn, na.rm = T),
                     Ldn_max = max(Ldn, na.rm = T),
                     Ldn_sd = sd(Ldn, na.rm = T),
                     
                     Ld = db_mean(Ld, na.rm = T),
                     Ln = db_mean(Ln, na.rm = T),
                     Ldn = db_mean(Ldn, na.rm = T),
                     estacion_nombre = last(estacion_nombre),
                     estacion_nombre_INI = last(estacion_nombre_INI),
                     estacion_region = last(estacion_region),
                     estacion_region_INI = last(estacion_region_INI)))
}


tabla <- function(x){
  return(x %>% 
           gt() %>% 
           fmt_number(locale = "es_CL",
                      decimals = 0) %>% 
           opt_stylize(style = 2,
                       color = "gray") %>% 
           opt_table_font(font = "Aptos Narrow") %>% 
           tab_options(table.font.size = px(14)))
}

# Librerías ----
library(tidyverse)
library(lubridate)
library(data.table)
library(progress)
library(openxlsx)
library(readxl)
library(scales)
library(gt)
library(units)
# Geográfico
library(sf)
# Estadísticas
library(psych)
# Visualización de NA
#+ https://cran.r-project.org/web/packages/naniar/vignettes/getting-started-w-naniar.html
library(visdat)
library(naniar)
library(stringr)
#+ Gráficos
library(ggplot2)
library(plotly)
library(patchwork)
#+ Colores
library(viridis)
library(colorRamps)

#+ Configuraciones propias
options(max.print=100)

#+ Tipografía gobCL
library(showtext)
font_add("gobCL",
         regular = "D:/ppriede/OneDrive - Ministerio Del Medio Ambiente/Bibliografia/Recursos graficos/DRLO/gobCL_Regular.otf",
         bold = "D:/ppriede/OneDrive - Ministerio Del Medio Ambiente/Bibliografia/Recursos graficos/DRLO/gobCL_Bold.otf")
showtext_auto()
#font_families()

#+ Theme DRLO
theme_DRLO <- 
  theme_light()+
  theme(text=element_text(family="gobCL",
                          size = 13))
theme_set(theme_DRLO)

#+ Estaciones de Ruido: Nombres y regiones
# estaciones_nombres <- read_delim("estaciones_nombres.csv",
#                                  delim = ",",
#                                  col_types = cols(estacion = "c"))

# Guardar cosas
#save.image("DATA/enviro.RData")

# Tamaño de elementos en el environment
# size = 0
# for (x in ls() ){
#   thisSize = object.size(get(x))
#   size = size + thisSize
#   message(x, " = ", appendLF = F); print(thisSize, units='Kb')
# }
# message("total workspace is ",appendLF = F); print(size, units='auto')


#Colores
color_Ld <- "#28C5BF"
#color_Ln <- "#1E948F"
color_Ln <- "#404080"
color_escala_ruido <- c("#2b83ba",
                        "#abdda4",
                        "#ffffbf",
                        "#fdae61",
                        "#d7191c")
