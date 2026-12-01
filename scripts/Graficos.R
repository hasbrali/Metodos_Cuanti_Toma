#===========================================================================================
#Proyecto: Percepción de la Toma de Dintilhac
#Objetivo de este script: Graficos
#Fecha: 14-11-2026
#==========================================================================================

library(tidyverse)
library(rio)
library(ggplot2)

df <- import("D:/Metodos_Cuanti_Toma/datos/procesados/DINTILHAC_procesada.rds")

#1. GRÁFICOS UNIVARIADOS


# 1.1 Distribución de Género
p1 <- df %>%
  filter(!is.na(demografica_genero)) %>%
  count(demografica_genero) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ggplot(aes(x = demografica_genero, y = Porcentaje)) +
  geom_col(fill = "#0072B2", width = 0.6) +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), vjust = -0.5, size = 3.5) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(title = "Distribución de la población por género",
       x = "Género", y = "Porcentaje (%)",
       caption = "Fuente: Encuesta DINTILHAC 2026") +
  theme_minimal()

ggsave("D:/Metodos_Cuanti_Toma/outputs/01_barras_genero.png", plot = p1, width = 6, height = 4, bg = "white")

# 1.2 Nivel de involucramiento
p2 <- df %>%
  filter(!is.na(nivel_involucramiento)) %>%
  count(nivel_involucramiento) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ggplot(aes(x = reorder(nivel_involucramiento, -Porcentaje), y = Porcentaje)) +
  geom_col(fill = "#009E73", width = 0.6) +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), vjust = -0.5, size = 3.5) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(title = "Nivel de información sobre el conflicto de escalas",
       x = "Nivel de involucramiento", y = "Porcentaje (%)",
       caption = "Fuente: Encuesta DINTILHAC 2026") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))

ggsave("D:/Metodos_Cuanti_Toma/outputs/02_barras_involucramiento.png", plot = p2, width = 7, height = 4, bg = "white")

# 1.3 Histograma del Índice de apoyo
p3 <- df %>%
  filter(!is.na(ind_apoyo_mov)) %>%
  ggplot(aes(x = ind_apoyo_mov)) +
  geom_histogram(bins = 10, fill = "#D55E00", color = "white") +
  scale_x_continuous(limits = c(1, 5), breaks = 1:5) +
  labs(title = "Distribución del Índice de apoyo a la movilización (1-5)",
       x = "Índice (Mayor valor = Mayor apoyo)", y = "Frecuencia (n)",
       caption = "Fuente: Encuesta DINTILHAC 2026") +
  theme_minimal()

ggsave("D:/Metodos_Cuanti_Toma/outputs/03_histograma_indice.png", plot = p3, width = 6, height = 4, bg = "white")

#2. GRÁFICOS BIVARIADOS


# 2.1 Género x Nivel de apoyo (Barras apiladas al 100%)

p4 <- df %>%
  filter(!is.na(demografica_genero), !is.na(ind_apoyo_cat)) %>%
  count(demografica_genero, ind_apoyo_cat) %>%
  group_by(demografica_genero) %>%
  mutate(Porcentaje = (n / sum(n))) %>%
  ungroup() %>%
  ggplot(aes(x = demografica_genero, y = Porcentaje, fill = ind_apoyo_cat)) +
  geom_col(position = "fill", width = 0.6) +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = c("En desacuerdo" = "tomato", 
                               "Neutral" = "gold", 
                               "De acuerdo" = "forestgreen")) +
  labs(title = "Nivel de apoyo a la movilización según género",
       x = "Género", y = "Porcentaje (%)", fill = "Nivel de apoyo",
       caption = "Fuente: Encuesta DINTILHAC 2026") +
  theme_minimal()

ggsave("D:/Metodos_Cuanti_Toma/outputs/04_bivariado_genero_apoyo.png", plot = p4, width = 7, height = 4, bg = "white")

# 2.2 Ciclo x Nivel de participación (Barras agrupadas)
# Usamos la paleta "Set1" que trae colores vivos (rojo, azul, verde)
p5 <- df %>%
  filter(!is.na(filtro_ciclo), !is.na(b1)) %>%
  mutate(Ciclo_Agrupado = case_when(
    filtro_ciclo %in% c("2do ciclo", "3er ciclo", "4to ciclo") ~ "2do-4to ciclo",
    filtro_ciclo %in% c("5to ciclo", "6to ciclo", "7mo ciclo") ~ "5to-7mo ciclo",
    filtro_ciclo %in% c("8vo ciclo", "9no ciclo", "10mo ciclo o +") ~ "8vo-10mo ciclo"
  )) %>%
  count(Ciclo_Agrupado, b1) %>%
  group_by(Ciclo_Agrupado) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ungroup() %>%
  ggplot(aes(x = b1, y = Porcentaje, fill = Ciclo_Agrupado)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  scale_fill_brewer(palette = "Set1") + # Paleta clásica de colores vivos
  labs(title = "Participación en movilizaciones según ciclo de estudios",
       x = "Nivel de participación", y = "Porcentaje (%)", fill = "Ciclo",
       caption = "Fuente: Encuesta DINTILHAC 2026") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))

ggsave("D:/Metodos_Cuanti_Toma/outputs/05_bivariado_ciclo_participacion.png", plot = p5, width = 8, height = 4, bg = "white")

# ==============================================================================
# GRÁFICOS DE LOS 4 INDICADORES (UNIVARIADOS Y BIVARIADOS)
# ==============================================================================

# ------------------------------------------------------------------------------
# GRÁFICOS UNIVARIADOS (Distribución de los Índices en 3 niveles)
# ------------------------------------------------------------------------------
# Categorizado los índices (1-5) en Bajo, Neutral y Alto.

# A. Índice de Apoyo a la movilización
p_ind_apoyo <- df %>%
  filter(!is.na(ind_apoyo_mov)) %>%
  mutate(Nivel = cut(ind_apoyo_mov, breaks = c(-Inf, 2.4, 3.6, Inf), 
                     labels = c("Bajo (Oposición)", "Neutral", "Alto (Apoyo)"))) %>%
  count(Nivel) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ggplot(aes(x = Nivel, y = Porcentaje)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), vjust = -0.5) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "Nivel de Apoyo a la Movilización", x = "Nivel", y = "Porcentaje (%)") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/06_ind_apoyo.png", plot = p_ind_apoyo, width = 6, height = 4, bg = "white")

# B. Índice de Eficacia Percibida
p_ind_eficacia <- df %>%
  filter(!is.na(ind_eficacia_percibida)) %>%
  mutate(Nivel = cut(ind_eficacia_percibida, breaks = c(-Inf, 2.4, 3.6, Inf), 
                     labels = c("Baja", "Neutral", "Alta"))) %>%
  count(Nivel) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ggplot(aes(x = Nivel, y = Porcentaje)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), vjust = -0.5) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "Percepción de Eficacia de las Protestas", x = "Nivel", y = "Porcentaje (%)") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/07_ind_eficacia.png", plot = p_ind_eficacia, width = 6, height = 4, bg = "white")

# C. Índice de Afectación Académica
p_ind_afectacion <- df %>%
  filter(!is.na(ind_afectacion_academica)) %>%
  mutate(Nivel = cut(ind_afectacion_academica, breaks = c(-Inf, 2.4, 3.6, Inf), 
                     labels = c("Baja", "Moderada", "Alta"))) %>%
  count(Nivel) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ggplot(aes(x = Nivel, y = Porcentaje)) +
  geom_col(fill = "indianred", width = 0.6) +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), vjust = -0.5) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "Afectación Académica por la Movilización", x = "Nivel", y = "Porcentaje (%)") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/08_ind_afectacion.png", plot = p_ind_afectacion, width = 6, height = 4, bg = "white")

# D. Índice de Evaluación de la Universidad
p_ind_eval_univ <- df %>%
  filter(!is.na(ind_eval_universidad)) %>%
  mutate(Nivel = cut(ind_eval_universidad, breaks = c(-Inf, 2.4, 3.6, Inf), 
                     labels = c("Mala evaluación", "Neutral", "Buena evaluación"))) %>%
  count(Nivel) %>%
  mutate(Porcentaje = (n / sum(n)) * 100) %>%
  ggplot(aes(x = Nivel, y = Porcentaje)) +
  geom_col(fill = "goldenrod", width = 0.6) +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), vjust = -0.5) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "Evaluación de la Gestión de la Universidad", x = "Nivel", y = "Porcentaje (%)") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/09_ind_eval_univ.png", plot = p_ind_eval_univ, width = 6, height = 4, bg = "white")
# ------------------------------------------------------------------------------
#GRÁFICOS BIVARIADOS (Promedio del índice según grupo)
# ------------------------------------------------------------------------------

# E. Apoyo según Escala de pago
p_cruce_apoyo <- df %>%
  filter(!is.na(demografica_escala), !is.na(ind_apoyo_mov)) %>%
  group_by(demografica_escala) %>%
  summarise(Media = mean(ind_apoyo_mov, na.rm = TRUE)) %>%
  ggplot(aes(x = demografica_escala, y = Media)) +
  geom_col(fill = "tomato", width = 0.6) +  # <--- AQUÍ SE DIBUJA LA BARRA
  geom_text(aes(label = round(Media, 2)), vjust = -0.5, fontface = "bold") +
  scale_y_continuous(limits = c(0, 5), breaks = seq(0, 5, 1)) + 
  labs(title = "Apoyo a la movilización según Escala de Pago",
       x = "Escala de Pago", y = "Media del Índice (0 a 5)",
       caption = "Nota: Mayor puntaje indica mayor apoyo") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/10_cruce_apoyo_escala.png", plot = p_cruce_apoyo, width = 7, height = 4, bg = "white")

# F. Eficacia según Género
p_cruce_eficacia <- df %>%
  filter(!is.na(demografica_genero), !is.na(ind_eficacia_percibida)) %>%
  group_by(demografica_genero) %>%
  summarise(Media = mean(ind_eficacia_percibida, na.rm = TRUE)) %>%
  ggplot(aes(x = demografica_genero, y = Media)) +
  geom_col(fill = "mediumpurple", width = 0.6) + 
  geom_text(aes(label = round(Media, 2)), vjust = -0.5, fontface = "bold") +
  scale_y_continuous(limits = c(0, 5), breaks = seq(0, 5, 1)) +
  labs(title = "Eficacia Percibida de las Protestas según Género",
       x = "Género", y = "Media del Índice (0 a 5)",
       caption = "Nota: Mayor puntaje indica mayor percepción de eficacia") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/11_cruce_eficacia_genero.png", plot = p_cruce_eficacia, width = 7, height = 4, bg = "white")

# G. Afectación Académica según Género
p_cruce_afectacion <- df %>%
  filter(!is.na(demografica_genero), !is.na(ind_afectacion_academica)) %>%
  group_by(demografica_genero) %>%
  summarise(Media = mean(ind_afectacion_academica, na.rm = TRUE)) %>%
  ggplot(aes(x = demografica_genero, y = Media)) +
  geom_col(fill = "chocolate", width = 0.6) + 
  geom_text(aes(label = round(Media, 2)), vjust = -0.5, fontface = "bold") +
  scale_y_continuous(limits = c(0, 5), breaks = seq(0, 5, 1)) +
  labs(title = "Afectación Académica según Género",
       x = "Género", y = "Media del Índice (0 a 5)",
       caption = "Nota: Mayor puntaje indica mayor estrés/interrupción") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/12_cruce_afectacion_genero.png", plot = p_cruce_afectacion, width = 7, height = 4, bg = "white")

# H. Evaluación de la Universidad según Escala de pago
p_cruce_eval_univ <- df %>%
  filter(!is.na(demografica_escala), !is.na(ind_eval_universidad)) %>%
  group_by(demografica_escala) %>%
  summarise(Media = mean(ind_eval_universidad, na.rm = TRUE)) %>%
  ggplot(aes(x = demografica_escala, y = Media)) +
  geom_col(fill = "slateblue", width = 0.6) + 
  geom_text(aes(label = round(Media, 2)), vjust = -0.5, fontface = "bold") +
  scale_y_continuous(limits = c(0, 5), breaks = seq(0, 5, 1)) +
  labs(title = "Evaluación de la Universidad según Escala de Pago",
       x = "Escala de Pago", y = "Media del Índice (0 a 5)",
       caption = "Nota: Mayor puntaje indica mejor evaluación de la universidad") +
  theme_minimal()
ggsave("D:/Metodos_Cuanti_Toma/outputs/13_cruce_evalUniv_escala.png", plot = p_cruce_eval_univ, width = 7, height = 4, bg = "white")
