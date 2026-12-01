#===========================================================================================
#Proyecto: Elaboración de INDICADORES
#Objetivo de este script: Analisis Descriptivo
#Fecha: 29-11-2026
#==========================================================================================

df <- df %>%
  mutate(
    # --- 1. Apoyo a la movilización
    inv_per_mov_1 = 6 - as.numeric(per_mov_1),
    inv_per_mov_2 = 6 - as.numeric(per_mov_2),
    inv_actores_4 = 6 - as.numeric(actores_4),
    ind_apoyo_mov = rowMeans(cbind(inv_per_mov_1, inv_per_mov_2, inv_actores_4), na.rm = TRUE),
    
    # --- 2. Eficacia percibida
    inv_d1 = 6 - as.numeric(d1), 
    d2_num = as.numeric(d2),     
    ind_eficacia_percibida = rowMeans(cbind(inv_d1, d2_num), na.rm = TRUE),
    
    # --- 3. Afectación académica 
    C3_num = as.numeric(C3),
    e2_num = as.numeric(e2),
    ind_afectacion_academica = rowMeans(cbind(C3_num, e2_num), na.rm = TRUE),
    
    # --- 4. Evaluación de la gestión universitaria
    inv_actores_1 = 6 - as.numeric(actores_1),
    inv_actores_3 = 6 - as.numeric(actores_3),
    ind_eval_universidad = rowMeans(cbind(inv_actores_1, inv_actores_3), na.rm = TRUE)
  )

# Etiquetas de los índices
attr(df$ind_apoyo_mov, "label") <- "Índice de apoyo a la movilización (1-5)"
attr(df$ind_eficacia_percibida, "label") <- "Índice de eficacia percibida de las protestas (1-5)"
attr(df$ind_afectacion_academica, "label") <- "Índice de afectación académica por la movilización (1-5)"
attr(df$ind_eval_universidad, "label") <- "Índice de evaluación de la gestión universitaria (1-5)"

export(df, "D:/Metodos_Cuanti_Toma/datos/procesados/DINTILHAC_procesada_Indicadores.rds")

#CRUCES BIVARIADOS DE LOS ÍNDICES 
# ------------------------------------------------------------------------------

# Cruce A: Apoyo a la movilización según Escala de pago
cruce_ind_apoyo <- df %>%
  filter(!is.na(demografica_escala)) %>%
  group_by(demografica_escala) %>%
  summarise(
    Media_Apoyo = round(mean(ind_apoyo_mov, na.rm = TRUE), 2),
    n_estudiantes = n()
  )

# Cruce B: Eficacia percibida según Género
cruce_ind_eficacia <- df %>%
  filter(!is.na(demografica_genero)) %>%
  group_by(demografica_genero) %>%
  summarise(
    Media_Eficacia = round(mean(ind_eficacia_percibida, na.rm = TRUE), 2),
    n_estudiantes = n()
  )

# Cruce C: Afectación académica según Género
cruce_ind_afectacion <- df %>%
  filter(!is.na(demografica_genero)) %>%
  group_by(demografica_genero) %>%
  summarise(
    Media_Afectacion = round(mean(ind_afectacion_academica, na.rm = TRUE), 2),
    n_estudiantes = n()
  )

# Cruce D: Evaluación de la universidad según Escala de pago
cruce_ind_eval_univ <- df %>%
  filter(!is.na(demografica_escala)) %>%
  group_by(demografica_escala) %>%
  summarise(
    Media_Eval_Universidad = round(mean(ind_eval_universidad, na.rm = TRUE), 2),
    n_estudiantes = n()
  )

# Exportamos todos los cruces a un solo Excel
export(list(
  "Apoyo_x_Escala" = cruce_ind_apoyo,
  "Eficacia_x_Genero" = cruce_ind_eficacia,
  "Afectacion_x_Genero" = cruce_ind_afectacion,
  "EvalUniv_x_Escala" = cruce_ind_eval_univ
), "outputs/05_cruces_indices.xlsx")
