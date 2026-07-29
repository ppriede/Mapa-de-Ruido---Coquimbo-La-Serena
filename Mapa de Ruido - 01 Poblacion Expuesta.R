source("00 Funciones.R")
# Rango de dB (dbA) para categorías de niveles de exposición
rango_dB = 1
# Factor de población, desde viviendas, estimar personas
factor_VIV_PERS = 3.1

# Fachadas ----
read_sf("Z:/Ruido/2. Mapas de Ruido/2.5 Mapa Coquimbo - La Serena/01 Datos de Entrada/Coquimbo - La Serena - Facade.gpkg") %>% 
  as_tibble() ->
  FACHADAS

# Edificios ----
read_sf("Z:/Ruido/2. Mapas de Ruido/2.5 Mapa Coquimbo - La Serena/01 Datos de Entrada/Coquimbo - La Serena - EDIF_FIX_PERS_POR_EDIF.gpkg") %>% 
  as_tibble() ->
  EDIFICIOS

# Estadísticas generales ----
EDIFICIOS %>%
  summarise(p50 = round(quantile(VIV_POR_EDIF,0.5)),
            p80 = round(quantile(VIV_POR_EDIF,0.8)),
            p90 = round(quantile(VIV_POR_EDIF,0.9)),
            p95 = round(quantile(VIV_POR_EDIF,0.95)),
            p99 = round(quantile(VIV_POR_EDIF,0.99)),
            p99_9 = round(quantile(VIV_POR_EDIF,0.999)))

### Fachadas Lden ----
FACHADAS %>% 
  select(BEZ,
         Z,
         LP4,
         geom) %>% 
  group_by(BEZ,
           Z) %>% 
  drop_na(LP4) %>% 
  replace_with_na(list(LP4 = -88)) %>% 
  drop_na(LP4) %>% 
  select(BEZ,
         Z,
         Lden = LP4,
         geom) %>% 
  mutate(Lden = cut(Lden,
                    breaks = c(-Inf,seq(35,80,rango_dB),Inf),
                    right=F)) ->
  FACHADAS_DRLO

#FACHADAS_DRLO

# Check: Verificamos espacialmente la información (QGIS)
# FACHADAS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 FACHADAS_DRLO 1dB.gpkg")

# Calculo de Factor para rango de nivel y piso de cada edificio
FACHADAS_DRLO %>% 
  ungroup() %>% 
  st_as_sf() %>% 
  mutate(AREA = st_area(.)) %>% 
  drop_units() %>% 
  as_tibble() %>% 
  group_by(BEZ,
           Z,
           Lden) %>% 
  summarise(AREA_Lden_Z = sum(AREA)) %>% 
  mutate(AREA_TOTAL_Z = sum(AREA_Lden_Z),
         FACTOR_Z = AREA_Lden_Z/AREA_TOTAL_Z,
         FACTOR_CHECK = sum(FACTOR_Z)) %>% 
  select(BEZ,
         Z,
         Lden,
         FACTOR_Z) ->
  FACHADAS_DRLO_FACTOR

FACHADAS_DRLO_FACTOR

# Cantidad de pisos por edificio
FACHADAS_DRLO_FACTOR %>% 
  group_by(BEZ) %>% 
  summarise(PISOS_EDIF = length(unique(Z))) ->
  PISOS_POR_EDIF

#### EXPUESTOS_DRLO ----
# Determinamos el nivel por cada piso y edificio
EDIFICIOS %>% 
  # Filtramos según datos de mayor fachada
  filter(BEZ %in% unique(FACHADAS_DRLO_FACTOR$BEZ)) %>% 
  # Incluimos la información de cantidad de pisos
  left_join(PISOS_POR_EDIF,
            by = "BEZ") %>% 
  # Calculamos la cantidad de viviendas por piso
  mutate(VIV_POR_PISO = VIV_POR_EDIF/PISOS_EDIF) %>% 
  # Incluimos el factor por nivel y por piso (incrementa la cantidad de filas)
  left_join(FACHADAS_DRLO_FACTOR,
            by = "BEZ") %>% 
  # Calculamos la cantidad de viviendas por nivel y por piso
  mutate(VIV_POR_EDIF = VIV_POR_PISO*FACTOR_Z) ->
  EXPUESTOS_DRLO

# Check: Guardamos el archivos para verificación espacial (QGIS)
# EXPUESTOS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 EXPUESTOS_DRLO 1dB.gpkg")

#### Resumen General ----
EXPUESTOS_DRLO %>% 
  group_by(Lden) %>% 
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>% 
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) %>% 
  tabla()

EXPUESTOS_DRLO %>% 
  group_by(Lden) %>% 
  summarise(VIV_POR_EDIF = round(sum(VIV_POR_EDIF)*factor_VIV_PERS,0)) %>% 
  mutate(TOTAL = round(sum(VIV_POR_EDIF),0),
         P = percent(round(VIV_POR_EDIF/TOTAL,2))) ->
  Lden_MIT0_General
# write.xlsx(sheetName = "Lden",
#            "DATA_III Minuta Resultado análisis MRGSU/MIT 0m EXPUESTOS_DRLO_Lden - Resumen General.xlsx")


#### Resumen por Comuna ----
EXPUESTOS_DRLO %>% 
  group_by(COMUNA,
           Lden) %>% 
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>% 
  arrange(Lden) %>% 
  pivot_wider(names_from = Lden,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>% 
  ungroup() %>% 
  tabla()

EXPUESTOS_DRLO %>% 
  group_by(COMUNA,
           Lden) %>% 
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>% 
  arrange(Lden) %>% 
  pivot_wider(names_from = Lden,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>% 
  ungroup() ->
  Lden_MIT0_Comuna
# write.xlsx(sheetName = "Lden COMUNA",
#            "DATA_III Minuta Resultado análisis MRGSU/MIT 0m EXPUESTOS_DRLO_Lden - Resumen Comuna.xlsx")


### Fachadas Ld ----
FACHADAS %>%
  select(BEZ,
         Z,
         LP1,
         geom) %>%
  group_by(BEZ,
           Z) %>%
  drop_na(LP1) %>%
  replace_with_na(list(LP1 = -88)) %>%
  drop_na(LP1) %>%
  select(BEZ,
         Z,
         Ld = LP1,
         geom) %>%
  mutate(Ld = cut(Ld,
                  breaks = c(-Inf,seq(35,80,rango_dB),Inf),
                  right=T)) ->
  FACHADAS_DRLO_Ld

# Check: Verificamos espacialmente la información (QGIS)
# FACHADAS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 FACHADAS_DRLO 1dB.gpkg")

# Calculo de Factor para rango de nivel y piso de cada edificio
FACHADAS_DRLO_Ld %>%
  ungroup() %>%
  st_as_sf() %>%
  mutate(AREA = st_area(.)) %>%
  drop_units() %>%
  as_tibble() %>%
  group_by(BEZ,
           Z,
           Ld) %>%
  summarise(AREA_Lden_Z = sum(AREA)) %>%
  mutate(AREA_TOTAL_Z = sum(AREA_Lden_Z),
         FACTOR_Z = AREA_Lden_Z/AREA_TOTAL_Z,
         FACTOR_CHECK = sum(FACTOR_Z)) %>%
  select(BEZ,
         Z,
         Ld,
         FACTOR_Z) ->
  FACHADAS_DRLO_FACTOR_Ld

# Cantidad de pisos por edificio
FACHADAS_DRLO_FACTOR_Ld %>%
  group_by(BEZ) %>%
  summarise(PISOS_EDIF = length(unique(Z))) ->
  PISOS_POR_EDIF_Ld

#### EXPUESTOS_DRLO ----
# Determinamos el nivel por cada piso y edificio
EDIFICIOS %>%
  # Filtramos según datos de mayor fachada
  filter(BEZ %in% unique(FACHADAS_DRLO_FACTOR_Ld$BEZ)) %>%
  # Incluimos la información de cantidad de pisos
  left_join(PISOS_POR_EDIF_Ld,
            by = "BEZ") %>%
  # Calculamos la cantidad de viviendas por piso
  mutate(VIV_POR_PISO = VIV_POR_EDIF/PISOS_EDIF) %>%
  # Incluimos el factor por nivel y por piso (incrementa la cantidad de filas)
  left_join(FACHADAS_DRLO_FACTOR_Ld,
            by = "BEZ") %>%
  # Calculamos la cantidad de viviendas por nivel y por piso
  mutate(VIV_POR_EDIF = VIV_POR_PISO*FACTOR_Z) ->
  EXPUESTOS_DRLO_Ld

# Check: Guardamos el archivos para verificación espacial (QGIS)
# EXPUESTOS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 EXPUESTOS_DRLO 1dB.gpkg")

#### Resumen General ----
EXPUESTOS_DRLO_Ld %>%
  group_by(Ld) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) %>%
  tabla()

EXPUESTOS_DRLO_Ld %>%
  group_by(Ld) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) %>%
  mutate_if(is.numeric, round, digits=0) ->
  Ld_MIT0_General
# write.xlsx(sheetName = "Ld",
#          "DATA_III Minuta Resultado análisis MRGSU/EXPUESTOS_DRLO_Ld - Resumen General.xlsx")


#### Resumen por Comuna ----
EXPUESTOS_DRLO_Ld %>%
  group_by(COMUNA,
           Ld) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  arrange(Ld) %>%
  pivot_wider(names_from = Ld,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>%
  ungroup() %>%
  tabla()

EXPUESTOS_DRLO_Ld %>%
  group_by(COMUNA,
           Ld) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  arrange(Ld) %>%
  pivot_wider(names_from = Ld,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>%
  ungroup() ->
  Ld_MIT0_Comuna
# write.xlsx(sheetName = "Ld",
#          "DATA_III Minuta Resultado análisis MRGSU/EXPUESTOS_DRLO_Ld - Resumen Comuna.xlsx")



### Fachadas Le ----
FACHADAS %>%
  select(BEZ,
         Z,
         LP2,
         geom) %>%
  group_by(BEZ,
           Z) %>%
  drop_na(LP2) %>%
  replace_with_na(list(LP2 = -88)) %>%
  drop_na(LP2) %>%
  select(BEZ,
         Z,
         Le = LP2,
         geom) %>%
  mutate(Le = cut(Le,
                  breaks = c(-Inf,seq(35,80,rango_dB),Inf),
                  right=T)) ->
  FACHADAS_DRLO_Le

# Check: Verificamos espacialmente la información (QGIS)
# FACHADAS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 FACHADAS_DRLO 1dB.gpkg")

# Calculo de Factor para rango de nivel y piso de cada edificio
FACHADAS_DRLO_Le %>%
  ungroup() %>%
  st_as_sf() %>%
  mutate(AREA = st_area(.)) %>%
  drop_units() %>%
  as_tibble() %>%
  group_by(BEZ,
           Z,
           Le) %>%
  summarise(AREA_Lden_Z = sum(AREA)) %>%
  mutate(AREA_TOTAL_Z = sum(AREA_Lden_Z),
         FACTOR_Z = AREA_Lden_Z/AREA_TOTAL_Z,
         FACTOR_CHECK = sum(FACTOR_Z)) %>%
  select(BEZ,
         Z,
         Le,
         FACTOR_Z) ->
  FACHADAS_DRLO_FACTOR_Le

# Cantidad de pisos por edificio
FACHADAS_DRLO_FACTOR_Le %>%
  group_by(BEZ) %>%
  summarise(PISOS_EDIF = length(unique(Z))) ->
  PISOS_POR_EDIF_Le

#### EXPUESTOS_DRLO ----
# Determinamos el nivel por cada piso y edificio
EDIFICIOS %>%
  # Filtramos según datos de mayor fachada
  filter(BEZ %in% unique(FACHADAS_DRLO_FACTOR_Le$BEZ)) %>%
  # Incluimos la información de cantidad de pisos
  left_join(PISOS_POR_EDIF_Le,
            by = "BEZ") %>%
  # Calculamos la cantidad de viviendas por piso
  mutate(VIV_POR_PISO = VIV_POR_EDIF/PISOS_EDIF) %>%
  # Incluimos el factor por nivel y por piso (incrementa la cantidad de filas)
  left_join(FACHADAS_DRLO_FACTOR_Le,
            by = "BEZ") %>%
  # Calculamos la cantidad de viviendas por nivel y por piso
  mutate(VIV_POR_EDIF = VIV_POR_PISO*FACTOR_Z) ->
  EXPUESTOS_DRLO_Le

# Check: Guardamos el archivos para verificación espacial (QGIS)
# EXPUESTOS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 EXPUESTOS_DRLO 1dB.gpkg")

#### Resumen General ----
EXPUESTOS_DRLO_Le %>%
  group_by(Le) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) %>%
  tabla()

EXPUESTOS_DRLO_Le %>%
  group_by(Le) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) ->
  Le_MIT0_General
# write.xlsx(sheetName = "Le",
#          "DATA_III Minuta Resultado análisis MRGSU/EXPUESTOS_DRLO_Le - Resumen General.xlsx")


#### Resumen por Comuna ----
EXPUESTOS_DRLO_Le %>%
  group_by(COMUNA,
           Le) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  arrange(Le) %>%
  pivot_wider(names_from = Le,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>%
  ungroup() %>%
  tabla()

EXPUESTOS_DRLO_Le %>%
  group_by(COMUNA,
           Le) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  arrange(Le) %>%
  pivot_wider(names_from = Le,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>%
  ungroup() ->
  Le_MIT0_Comuna
# write.xlsx(sheetName = "Le",
#          "DATA_III Minuta Resultado análisis MRGSU/EXPUESTOS_DRLO_Le - Resumen Comuna.xlsx")


### Fachadas Ln ----
FACHADAS %>%
  select(BEZ,
         Z,
         LP3,
         geom) %>%
  group_by(BEZ,
           Z) %>%
  drop_na(LP3) %>%
  replace_with_na(list(LP3 = -88)) %>%
  drop_na(LP3) %>%
  select(BEZ,
         Z,
         Ln = LP3,
         geom) %>%
  mutate(Ln = cut(Ln,
                  breaks = c(-Inf,seq(35,80,rango_dB),Inf),
                  right=F)) ->
  FACHADAS_DRLO_Ln

# Check: Verificamos espacialmente la información (QGIS)
# FACHADAS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 FACHADAS_DRLO 1dB.gpkg")

# Calculo de Factor para rango de nivel y piso de cada edificio
FACHADAS_DRLO_Ln %>%
  ungroup() %>%
  st_as_sf() %>%
  mutate(AREA = st_area(.)) %>%
  drop_units() %>%
  as_tibble() %>%
  group_by(BEZ,
           Z,
           Ln) %>%
  summarise(AREA_Lden_Z = sum(AREA)) %>%
  mutate(AREA_TOTAL_Z = sum(AREA_Lden_Z),
         FACTOR_Z = AREA_Lden_Z/AREA_TOTAL_Z,
         FACTOR_CHECK = sum(FACTOR_Z)) %>%
  select(BEZ,
         Z,
         Ln,
         FACTOR_Z) ->
  FACHADAS_DRLO_FACTOR_Ln

# Cantidad de pisos por edificio
FACHADAS_DRLO_FACTOR_Ln %>%
  group_by(BEZ) %>%
  summarise(PISOS_EDIF = length(unique(Z))) ->
  PISOS_POR_EDIF_Ln

#### EXPUESTOS_DRLO ----
# Determinamos el nivel por cada piso y edificio
EDIFICIOS %>%
  # Filtramos según datos de mayor fachada
  filter(BEZ %in% unique(FACHADAS_DRLO_FACTOR_Ln$BEZ)) %>%
  # Incluimos la información de cantidad de pisos
  left_join(PISOS_POR_EDIF_Ln,
            by = "BEZ") %>%
  # Calculamos la cantidad de viviendas por piso
  mutate(VIV_POR_PISO = VIV_POR_EDIF/PISOS_EDIF) %>%
  # Incluimos el factor por nivel y por piso (incrementa la cantidad de filas)
  left_join(FACHADAS_DRLO_FACTOR_Ln,
            by = "BEZ") %>%
  # Calculamos la cantidad de viviendas por nivel y por piso
  mutate(VIV_POR_EDIF = VIV_POR_PISO*FACTOR_Z) ->
  EXPUESTOS_DRLO_Ln

# Check: Guardamos el archivos para verificación espacial (QGIS)
# EXPUESTOS_DRLO %>%
#   st_as_sf() %>%
#   st_write("DATA_NPCAR/MZ1-2-3-4-5-6-7 EXPUESTOS_DRLO 1dB.gpkg")

#### Resumen General ----
EXPUESTOS_DRLO_Ln %>%
  group_by(Ln) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) %>%
  tabla()

EXPUESTOS_DRLO_Ln %>%
  group_by(Ln) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  mutate(TOTAL = sum(VIV_POR_EDIF),
         P = percent(round(VIV_POR_EDIF/TOTAL,3))) ->
  Ln_MIT0_General
# write.xlsx(sheetName = "Ln",
#          "DATA_III Minuta Resultado análisis MRGSU/MIT 0m EXPUESTOS_DRLO_Ln - Resumen General.xlsx")


#### Resumen por Comuna ----
EXPUESTOS_DRLO_Ln %>%
  group_by(COMUNA,
           Ln) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  arrange(Ln) %>%
  pivot_wider(names_from = Ln,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>%
  ungroup() %>%
  tabla()

EXPUESTOS_DRLO_Ln %>%
  group_by(COMUNA,
           Ln) %>%
  summarise(VIV_POR_EDIF = sum(VIV_POR_EDIF)*factor_VIV_PERS) %>%
  arrange(Ln) %>%
  pivot_wider(names_from = Ln,
              values_from = VIV_POR_EDIF,
              names_vary = "slowest") %>%
  ungroup() ->
  Ln_MIT0_Comuna
# write.xlsx(sheetName = "Ln",
#          "DATA_III Minuta Resultado análisis MRGSU/MIT 0m EXPUESTOS_DRLO_Ln - Resumen Comuna.xlsx")



# Exportar ----
write.xlsx(list("Ld General" = Ld_MIT0_General,
                "Ld Comuna" = Ld_MIT0_Comuna,
                "Le General" = Le_MIT0_General,
                "Le Comuna" = Le_MIT0_Comuna,
                "Ln General" = Ln_MIT0_General,
                "Ln Comuna" = Ln_MIT0_Comuna,
                "Lden General" = Lden_MIT0_General,
                "Lden Comuna" = Lden_MIT0_Comuna),
           "DATA/Expuestos DRLO Coquimbo - La Serena - Ld, Le, Ln, Lden.xlsx")


