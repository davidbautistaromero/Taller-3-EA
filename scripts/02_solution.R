# ============================================================
# 02_solution.R - Análisis de Control Sintético
# ============================================================
# 
# Descripción:
# Este script implementa el método de Control Sintético (Abadie et al.)
# para evaluar el efecto causal de un programa de incentivos en:
# 1. Ganancias de la empresa (log_revenue)
# 2. Accidentes de tránsito (accidents_std)
#
# Estructura del análisis:
# - Sección 1: Configuración y carga de datos
# - Sección 2: Análisis exploratorio (gráficas descriptivas)
# - Sección 3: Control Sintético para Ganancias
# - Sección 4: Control Sintético para Accidentes
# - Sección 5: Análisis comparativo (Gráficas de efectos)
# - Sección 6: Comparación de métodos (Abadie vs Regresión)
# - Sección 7: Test de Placebos (Inferencia)
#
# Unidad tratada: Ciudad 8
# Fecha de tratamiento: Abril 2024
# ============================================================

# ------------------------------
# 1. CONFIGURACIÓN Y CARGA DE DATOS
# ------------------------------

# Cargar configuración base (paquetes, rutas, funciones auxiliares)
source(here("scripts","00_config.R"))

# Construir ruta al archivo de datos
data_path <- file.path(dirname(script_dir), "datasets", "CS_data.dta")

# Importar datos desde Stata y convertir a data.frame
# Nota: Convertimos a data.frame porque dataprep() no funciona bien con tibbles
cs_data <- read_dta(data_path) %>%
  as.data.frame()

# ------------------------------
# 1.1 Conversión de fecha mensual de Stata
# ------------------------------
# En Stata, las fechas mensuales (%tm) se almacenan como número de meses
# desde enero de 1960. Por ejemplo:
# - Enero 1960 = 0
# - Enero 2018 = 696 (58 años × 12 meses)
# - Febrero 2018 = 697

cs_data <- cs_data %>%
  mutate(
    # Crear fecha: añadir los meses a la fecha base (1960-01-01)
    date_converted = as.Date("1960-01-01") + months(date),
    
    # Extraer año y mes como variables separadas (útil para análisis)
    year = year(date_converted),
    month = month(date_converted),
    
    # Crear variable año-mes en formato texto (ej: "2024-01")
    year_month = format(date_converted, "%Y-%m"),
    
    # Crear logaritmo de ganancias (para reducir heterocedasticidad)
    log_revenue = log(revenue),
    
    # Convertir city_id a numérico (requerido por dataprep)
    city_id = as.numeric(city_id)
  )

# Definir fecha de tratamiento: Abril 2024
treatment_date <- as.Date("2024-04-01")


# ============================================================
# 2. ANÁLISIS EXPLORATORIO
# ============================================================
# Crear gráficas descriptivas para visualizar las tendencias
# de la Ciudad 8 (tratada) vs. ciudades de control antes y después
# del tratamiento

# ------------------------------
# 2.1 Gráfica: Evolución de Ganancias (Niveles)
# ------------------------------

plot_a <- ggplot(cs_data, aes(x = date_converted, y = revenue, group = city_id)) +
  # Ciudades de control en gris con transparencia
  geom_line(data = subset(cs_data, city_id != 8), 
            color = "grey70", alpha = 0.6, size = 0.5) +
  # Ciudad 8 (tratada) en azul oscuro destacado
  geom_line(data = subset(cs_data, city_id == 8), 
            color = "darkblue", size = 1.2) +
  # Línea vertical indicando el inicio del tratamiento
  geom_vline(xintercept = as.numeric(treatment_date), 
             linetype = "dashed", color = "black") +
  # Etiquetas y tema
  labs(
    title = "Evolución de las Ganancias de la Empresa por Ciudad",
    subtitle = "Comparación Ciudad 8 vs. Grupo de Control",
    x = "Fecha",
    y = "Ganancias (Revenue)",
    caption = "Línea punteada indica el inicio del tratamiento (Abril 2024)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

print(plot_a)

# Guardar gráfico en stores
ggsave(
  filename = store_file("evolucion_ganancias_ciudad8.png"),
  plot = plot_a,
  width = 10,
  height = 6,
  dpi = 600
)

# ------------------------------
# 2.2 Gráfica: Evolución de Log(Ganancias)
# ------------------------------
# El logaritmo ayuda a visualizar cambios porcentuales
# y estabiliza la varianza

plot_b <- ggplot(cs_data, aes(x = date_converted, y = log_revenue, group = city_id)) +
  geom_line(data = subset(cs_data, city_id != 8), 
            color = "grey70", alpha = 0.6, size = 0.5) +
  geom_line(data = subset(cs_data, city_id == 8), 
            color = "darkblue", size = 1.2) +
  geom_vline(xintercept = as.numeric(treatment_date), 
             linetype = "dashed", color = "black") +
  labs(
    title = "Evolución del Logaritmo de las Ganancias de la Empresa por Ciudad",
    subtitle = "Comparación Ciudad 8 vs. Grupo de Control",
    x = "Fecha",
    y = "Log(Ganancias)",
    caption = "Línea punteada indica el inicio del tratamiento (Abril 2024)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

print(plot_b)

ggsave(
  filename = store_file("evolucion_log_ganancias_ciudad8.png"),
  plot = plot_b,
  width = 10,
  height = 6,
  dpi = 600
)

# ------------------------------
# 2.3 Gráfica: Evolución de Accidentes Estandarizados
# ------------------------------

plot_c <- ggplot(cs_data, aes(x = date_converted, y = accidents_std, group = city_id)) +
  geom_line(data = subset(cs_data, city_id != 8), 
            color = "grey70", alpha = 0.6, size = 0.5) +
  geom_line(data = subset(cs_data, city_id == 8), 
            color = "darkblue", size = 1.2) +
  geom_vline(xintercept = as.numeric(treatment_date), 
             linetype = "dashed", color = "black") +
  labs(
    title = "Evolución de Accidentes Estandarizados por Ciudad",
    subtitle = "Comparación Ciudad 8 vs. Grupo de Control",
    x = "Fecha",
    y = "Accidentes Estandarizados",
    caption = "Línea punteada indica el inicio del tratamiento (Abril 2024)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

print(plot_c)

ggsave(
  filename = store_file("evolucion_accidentes_std_ciudad8.png"),
  plot = plot_c,
  width = 10,
  height = 6,
  dpi = 600
)


# ============================================================
# 3. CONTROL SINTÉTICO: GANANCIAS (LOG)
# ============================================================
# Implementamos el método de Abadie et al. para construir
# un "control sintético" de la Ciudad 8 usando una combinación
# ponderada de las ciudades de control

# ------------------------------
# 3.1 Definir períodos y controles
# ------------------------------

# Identificar el número de mes correspondiente a Enero 2024
# (usaremos este mes para medir las covariables predictoras)
periodo_predictores <- cs_data %>%
  filter(year == 2024 & month == 1) %>%
  pull(month_number) %>% 
  unique()

# Identificar el inicio del tratamiento (Abril 2024)
periodo_tratamiento <- cs_data %>%
  filter(year == 2024 & month == 4) %>%
  pull(month_number) %>% 
  unique()

# Definir el periodo de optimización (todo el pre-tratamiento hasta Marzo 2024)
# El algoritmo minimiza el error en este período
periodo_optimizacion <- 1:(periodo_tratamiento - 1)

# Identificar las ciudades de control (todas excepto la Ciudad 8)
ids_control <- unique(cs_data$city_id[cs_data$city_id != 8])

# ------------------------------
# 3.2 Configuración de dataprep() para Ganancias
# ------------------------------
# dataprep() prepara los datos para el algoritmo de control sintético
# Especificamos:
# - Variables predictoras: covariables medidas en Enero 2024
# - Variable dependiente rezagada: Log(Revenue) en Enero 2024
# - Período de optimización: todo el pre-tratamiento

dataprep_out <- dataprep(
  foo = cs_data,
  
  # Variables predictoras estándar (covariables)
  predictors = c("drivers_active", 
                 "avg_income_per_hour", 
                 "total_trips", 
                 "accidents_std"),
  
  # Operador: "mean" toma el promedio en el período especificado
  predictors.op = "mean",
  time.predictors.prior = periodo_predictores, 
  
  # Variable dependiente rezagada (Log Revenue en Enero 2024)
  # Esto ayuda a capturar la tendencia previa
  special.predictors = list(
    list("log_revenue", periodo_predictores, "mean")
  ),
  
  # Configuración de variables de identificación
  dependent = "log_revenue",
  unit.variable = "city_id",
  time.variable = "month_number",
  treatment.identifier = 8,
  controls.identifier = ids_control,
  
  # Periodo sobre el cual se minimiza el error cuadrático medio (MSPE)
  time.optimize.ssr = periodo_optimizacion,
  
  # Periodo para graficar (toda la serie)
  time.plot = 1:max(cs_data$month_number)
)

# ------------------------------
# 3.3 Ejecución del algoritmo de Control Sintético
# ------------------------------
# synth() calcula los pesos óptimos que minimizan el MSPE
# sujeto a restricciones: pesos ≥ 0 y suma de pesos = 1

synth_out <- synth(data.prep.obj = dataprep_out)

# ------------------------------
# 3.4 Tabla de Balance de Predictores
# ------------------------------
# Esta tabla muestra qué tan bien el control sintético
# replica las características de la Ciudad 8 en el pre-tratamiento

synth_tables <- synth.tab(dataprep.res = dataprep_out, synth.res = synth_out)

print(synth_tables$tab.pred)


# ------------------------------
# 3.5 Comparación: Pesos de Abadie vs. Pesos de Regresión
# ------------------------------
# Comparamos dos métodos para calcular pesos:
# 1. Abadie (Control Sintético): minimiza MSPE con restricciones
# 2. Regresión MCO: sin restricciones de no negatividad

# Preparar datos en formato ancho para regresión
data_wide <- cs_data %>%
  select(month_number, city_id, log_revenue) %>%
  pivot_wider(
    names_from = city_id,
    names_prefix = "city_",
    values_from = log_revenue
  ) %>%
  arrange(month_number)

# Filtrar solo datos pre-tratamiento
data_pre <- data_wide %>%
  filter(month_number < periodo_tratamiento)

# Vector Y1 (Variable dependiente): Log Revenue de la Ciudad 8
Y1_pre <- data_pre$city_8

# Matriz Y0 (Variables explicativas): Log Revenue de las ciudades de control
Y0_pre <- data_pre %>%
  select(-month_number, -city_8) %>%
  as.matrix()

# Correr regresión MCO sin intercepto
# Y1 = β1*City1 + β2*City2 + ... + βn*Cityn
reg_model <- lm(Y1_pre ~ Y0_pre - 1)

# Extraer coeficientes (pesos de regresión)
weights_regression <- coef(reg_model)

# Extraer IDs de ciudad desde los nombres de las columnas
city_ids_reg <- as.numeric(gsub("city_", "", colnames(Y0_pre)))

# Recuperar pesos del control sintético (Abadie)
weights_abadie <- synth_out$solution.w
control_ids <- as.numeric(rownames(weights_abadie))

# Crear data frames de pesos
df_abadie <- data.frame(
  city_id = control_ids,
  Pesos_Abadie = as.numeric(weights_abadie)
)

df_regression <- data.frame(
  city_id = city_ids_reg,
  Pesos_Regresion = as.numeric(weights_regression)
)

# Unir ambos conjuntos de pesos
tabla_pesos <- df_regression %>%
  full_join(df_abadie, by = "city_id") %>%
  mutate(
    Ciudad = paste0("Ciudad ", city_id),
    # Reemplazar NA por 0 si es necesario
    Pesos_Abadie = ifelse(is.na(Pesos_Abadie), 0, Pesos_Abadie),
    Pesos_Regresion = ifelse(is.na(Pesos_Regresion), 0, Pesos_Regresion)
  ) %>%
  arrange(city_id) %>%
  select(Ciudad, Pesos_Abadie, Pesos_Regresion)

print(tabla_pesos, digits = 4)


# ============================================================
# 4. CONTROL SINTÉTICO: ACCIDENTES
# ============================================================
# Aplicamos el mismo método para analizar el efecto del programa
# sobre los accidentes de tránsito

# ------------------------------
# 4.1 Configuración de dataprep() para Accidentes
# ------------------------------

dataprep_acc <- dataprep(
  foo = cs_data,
  
  # Variables predictoras (excluimos accidents_std de los predictores
  # porque es la variable dependiente)
  predictors = c("drivers_active", 
                 "avg_income_per_hour", 
                 "total_trips"),
  
  predictors.op = "mean",
  time.predictors.prior = periodo_predictores, 
  
  # Variable dependiente rezagada (Accidents Std en Enero 2024)
  special.predictors = list(
    list("accidents_std", periodo_predictores, "mean")
  ),
  
  # Configuración de variables de identificación
  dependent = "accidents_std",
  unit.variable = "city_id",
  time.variable = "month_number",
  treatment.identifier = 8,
  controls.identifier = ids_control,
  
  # Periodo de optimización
  time.optimize.ssr = periodo_optimizacion,
  
  # Periodo para graficar
  time.plot = 1:max(cs_data$month_number)
)

# ------------------------------
# 4.2 Ejecución del algoritmo
# ------------------------------

synth_acc <- synth(data.prep.obj = dataprep_acc)

# ------------------------------
# 4.3 Extraer y mostrar pesos
# ------------------------------

pesos_acc <- data.frame(
  Ciudad = rownames(synth_acc$solution.w),
  Peso = as.numeric(synth_acc$solution.w)
) %>%
  mutate(Ciudad = paste("Ciudad", Ciudad)) %>%
  arrange(desc(Peso))

cat("\n=== PESOS DEL CONTROL SINTÉTICO: ACCIDENTES ===\n")
print(pesos_acc, digits = 4)

# ------------------------------
# 4.4 Exportar tabla de pesos a LaTeX
# ------------------------------

latex_pesos_acc <- paste0(
  "\\begin{table}[htbp]\n",
  "\\centering\n",
  "\\caption{Pesos del Control Sintético para Accidentes Estandarizados}\n",
  "\\label{tab:pesos_accidentes}\n",
  "\\begin{tabular}{lc}\n",
  "\\hline\\hline\n",
  "Ciudad de Control & Peso \\\\\n",
  "\\hline\n"
)

for(i in 1:nrow(pesos_acc)) {
  latex_pesos_acc <- paste0(
    latex_pesos_acc,
    sprintf("%s & %.4f \\\\\n", pesos_acc$Ciudad[i], pesos_acc$Peso[i])
  )
}

latex_pesos_acc <- paste0(
  latex_pesos_acc,
  "\\hline\\hline\n",
  "\\end{tabular}\n",
  "\\vspace{0.2cm}\n\n",
  "\\begin{minipage}{0.9\\textwidth}\n",
  "\\small\n",
  "\\textit{Notas:} Los pesos representan la contribución de cada ciudad de control ",
  "en la construcción del control sintético para la Ciudad 8. ",
  "Los pesos están ordenados de mayor a menor. ",
  "La suma de todos los pesos es igual a 1.\n",
  "\\end{minipage}\n",
  "\\end{table}\n"
)

output_file_pesos <- store_file("tabla_pesos_accidentes.tex")
if(file.exists(output_file_pesos)) file.remove(output_file_pesos)
writeLines(latex_pesos_acc, output_file_pesos)

# ------------------------------
# 4.5 Gráfica: Serie Real vs. Serie Sintética (Accidentes)
# ------------------------------

# Extraer series de tiempo
Y1_real <- dataprep_acc$Y1plot
Y0_sintetico <- dataprep_acc$Y0plot %*% synth_acc$solution.w

# Preparar datos para graficar
plot_data_acc <- data.frame(
  month_number = as.numeric(rownames(Y1_real)),
  Real = as.numeric(Y1_real),
  Sintetico = as.numeric(Y0_sintetico)
) %>%
  left_join(
    cs_data %>% select(month_number, date_converted) %>% distinct(), 
    by = "month_number"
  ) %>%
  pivot_longer(cols = c("Real", "Sintetico"), 
               names_to = "Tipo", 
               values_to = "Accidentes")

# Crear gráfica
plot_acc <- ggplot(plot_data_acc, 
                   aes(x = date_converted, y = Accidentes, 
                       color = Tipo, linetype = Tipo)) +
  geom_line(size = 1) +
  geom_vline(xintercept = as.Date("2024-04-01"), 
             linetype = "dashed", color = "black") +
  scale_color_manual(values = c("Real" = "darkblue", "Sintetico" = "darkred")) +
  scale_linetype_manual(values = c("Real" = "solid", "Sintetico" = "dashed")) +
  labs(
    title = "Efecto del Programa sobre los Accidentes de Tránsito",
    subtitle = "Ciudad 8 (Observada) vs. Ciudad 8 (Sintética)",
    x = "Fecha",
    y = "Accidentes (Estandarizados)",
    caption = "Línea vertical indica el inicio del tratamiento (Abril 2024)"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(plot_acc)

ggsave(
  filename = store_file("control_sintetico_accidentes.png"),
  plot = plot_acc,
  width = 10,
  height = 6,
  dpi = 600
)


# ============================================================
# 5. ANÁLISIS DE EFECTOS (GAPS)
# ============================================================
# Calculamos la "brecha" (gap) entre la serie real y la serie sintética
# Gap = Y_real - Y_sintético
# Un gap positivo indica que el tratamiento aumentó la variable
# Un gap negativo indica que el tratamiento disminuyó la variable

# ------------------------------
# 5.1 Calcular Gaps para Ganancias
# ------------------------------

gaps_revenue <- dataprep_out$Y1plot - (dataprep_out$Y0plot %*% synth_out$solution.w)

data_plot_rev <- data.frame(
  month_number = as.numeric(rownames(gaps_revenue)),
  gap = as.numeric(gaps_revenue)
) %>%
  left_join(
    cs_data %>% select(month_number, date_converted) %>% distinct(), 
    by = "month_number"
  )

# Gráfico 1: Efecto en Ganancias (Log)
p1 <- ggplot(data_plot_rev, aes(x = date_converted, y = gap)) +
  geom_line(color = "darkblue", size = 0.8) +
  geom_hline(yintercept = 0, linetype = "solid", color = "grey50") +
  geom_vline(xintercept = as.Date("2024-04-01"), 
             linetype = "dashed", color = "red") +
  labs(
    title = "Efecto en Ganancias (log)",
    subtitle = "Diferencia: Observado - Sintético",
    x = "Fecha",
    y = "Efecto Estimado (Log Puntos)"
  ) +
  theme_minimal()

# ------------------------------
# 5.2 Calcular Gaps para Accidentes
# ------------------------------

gaps_acc <- dataprep_acc$Y1plot - (dataprep_acc$Y0plot %*% synth_acc$solution.w)

data_plot_acc_gap <- data.frame(
  month_number = as.numeric(rownames(gaps_acc)),
  gap = as.numeric(gaps_acc)
) %>%
  left_join(
    cs_data %>% select(month_number, date_converted) %>% distinct(), 
    by = "month_number"
  )

# Gráfico 2: Efecto en Accidentes
p2 <- ggplot(data_plot_acc_gap, aes(x = date_converted, y = gap)) +
  geom_line(color = "darkred", size = 0.8) +
  geom_hline(yintercept = 0, linetype = "solid", color = "grey50") +
  geom_vline(xintercept = as.Date("2024-04-01"), 
             linetype = "dashed", color = "black") +
  labs(
    title = "Efecto en Accidentes (std)",
    subtitle = "Diferencia: Observado - Sintético",
    x = "Fecha",
    y = "Efecto Estimado (Desv. Std.)"
  ) +
  theme_minimal()

# ------------------------------
# 5.3 Combinar en un panel (1 fila, 2 columnas)
# ------------------------------

panel_gaps <- grid.arrange(p1, p2, ncol = 2, 
                           top = "Estimación del Efecto Causal del Programa de Incentivos")

print(panel_gaps)

# Guardar gráfico combinado
ggsave(
  filename = store_file("efectos_combinados_gaps.png"),
  plot = panel_gaps,
  width = 14,
  height = 6,
  dpi = 600
)


# ============================================================
# 6. COMPARACIÓN DE MÉTODOS: ABADIE VS REGRESIÓN
# ============================================================
# Comparamos el ajuste pre-tratamiento de ambos métodos
# usando el RMSPE (Root Mean Squared Prediction Error)

# ------------------------------
# 6.1 Preparar datos para regresión (Accidentes)
# ------------------------------

data_wide_acc <- cs_data %>%
  select(month_number, city_id, accidents_std) %>%
  pivot_wider(
    names_from = city_id,
    names_prefix = "city_",
    values_from = accidents_std
  ) %>%
  arrange(month_number)

data_pre_acc <- data_wide_acc %>%
  filter(month_number < periodo_tratamiento)

Y1_pre_acc <- data_pre_acc$city_8
Y0_pre_acc <- data_pre_acc %>% select(-month_number, -city_8) %>% as.matrix()

# Correr regresión MCO (sin intercepto)
reg_model_acc <- lm(Y1_pre_acc ~ Y0_pre_acc - 1)
weights_reg_acc <- coef(reg_model_acc)

# ------------------------------
# 6.2 Calcular RMSPE para ambos métodos
# ------------------------------

# Función auxiliar para calcular RMSPE
calc_rmspe <- function(real, estimado) {
  sqrt(mean((real - estimado)^2))
}

# A. RMSPE para el método SYNTH (Abadie)
Y1_real_pre <- dataprep_acc$Y1plot[periodo_optimizacion, ]
Y0_control_pre <- dataprep_acc$Y0plot[periodo_optimizacion, ]
Y1_synth_hat_pre <- Y0_control_pre %*% synth_acc$solution.w

rmspe_synth <- calc_rmspe(Y1_real_pre, Y1_synth_hat_pre)

# B. RMSPE para el método REGRESIÓN
Y1_reg_hat_pre <- Y0_pre_acc %*% weights_reg_acc

rmspe_reg <- calc_rmspe(Y1_pre_acc, Y1_reg_hat_pre)

# ------------------------------
# 6.3 Crear tabla de resultados
# ------------------------------

tabla_rmspe <- data.frame(
  Metodo = c("Control Sintético (Abadie)", "Pesos de Regresión (MCO)"),
  RMSPE_Pre_Tratamiento = c(rmspe_synth, rmspe_reg)
)

cat("\n=== COMPARACIÓN DE RMSPE ===\n")
print(tabla_rmspe)

# ------------------------------
# 6.4 Exportar tabla RMSPE a LaTeX
# ------------------------------

latex_rmspe <- paste0(
  "\\begin{table}[htbp]\n",
  "\\centering\n",
  "\\caption{Comparación de RMSPE Pre-Tratamiento: Control Sintético vs. Regresión}\n",
  "\\label{tab:rmspe_comparacion}\n",
  "\\begin{tabular}{lc}\n",
  "\\hline\\hline\n",
  "Método & RMSPE Pre-Tratamiento \\\\\n",
  "\\hline\n"
)

for(i in 1:nrow(tabla_rmspe)) {
  latex_rmspe <- paste0(
    latex_rmspe,
    sprintf("%s & %.6f \\\\\n", 
            tabla_rmspe$Metodo[i], 
            tabla_rmspe$RMSPE_Pre_Tratamiento[i])
  )
}

latex_rmspe <- paste0(
  latex_rmspe,
  "\\hline\\hline\n",
  "\\end{tabular}\n",
  "\\vspace{0.2cm}\n\n",
  "\\begin{minipage}{0.9\\textwidth}\n",
  "\\small\n",
  "\\textit{Notas:} RMSPE = Root Mean Squared Prediction Error. ",
  "Mide el ajuste promedio del modelo sintético a la unidad tratada ",
  "en el periodo pre-tratamiento. Un valor menor indica mejor ajuste. ",
  "El Control Sintético (Abadie) minimiza el RMSPE sujeto a restricciones ",
  "de no negatividad y suma igual a 1. El método de regresión (MCO) ",
  "estima pesos sin estas restricciones.\n",
  "\\end{minipage}\n",
  "\\end{table}\n"
)

output_file_rmspe <- store_file("tabla_rmspe_comparacion.tex")
if(file.exists(output_file_rmspe)) file.remove(output_file_rmspe)
writeLines(latex_rmspe, output_file_rmspe)


# ============================================================
# 7. TEST DE PLACEBOS (INFERENCIA)
# ============================================================
# Realizamos "placebo tests" para evaluar la significancia estadística
# del efecto estimado. La idea es aplicar el mismo método a todas
# las ciudades, tratando a cada una como si fuera la tratada.
# Si el efecto de la Ciudad 8 es significativamente mayor que los
# efectos placebos, entonces tenemos evidencia de un efecto real.

# ------------------------------
# 7.1 Función para correr placebos
# ------------------------------
# Esta función aplica el control sintético a todas las ciudades,
# tratando a cada una como si fuera la tratada

correr_placebos <- function(variable_dep, predictores_lista) {
  
  lista_brechas <- list()
  lista_mspe_ratio <- list()
    
  # Obtener todas las ciudades
  todas_ciudades <- unique(cs_data$city_id)
  
  for (ciudad_ficticia in todas_ciudades) {
    
    # Definir controles (todos menos la ciudad ficticia actual)
    controles_ficticios <- todas_ciudades[todas_ciudades != ciudad_ficticia]
    
    # Configurar dataprep para esta iteración
    dataprep_iter <- dataprep(
      foo = cs_data,
      predictors = predictores_lista,
      predictors.op = "mean",
      time.predictors.prior = periodo_predictores,
      special.predictors = list(list(variable_dep, periodo_predictores, "mean")),
      dependent = variable_dep,
      unit.variable = "city_id",
      time.variable = "month_number",
      treatment.identifier = ciudad_ficticia,
      controls.identifier = controles_ficticios,
      time.optimize.ssr = periodo_optimizacion,
      time.plot = 1:max(cs_data$month_number)
    )
    
    # Correr Synth (capturar errores por si alguna ciudad no converge)
    synth_iter <- try(synth(data.prep.obj = dataprep_iter), silent = TRUE)
    
    if(!inherits(synth_iter, "try-error")) {
      # Calcular Brecha (Gap)
      gap <- dataprep_iter$Y1plot - (dataprep_iter$Y0plot %*% synth_iter$solution.w)
      
      # Guardar en un data frame
      df_gap <- data.frame(
        month_number = as.numeric(rownames(gap)),
        gap = as.numeric(gap),
        city_id = ciudad_ficticia,
        tipo = ifelse(ciudad_ficticia == 8, "Tratada (Ciudad 8)", "Placebo")
      )
      lista_brechas[[paste0("c", ciudad_ficticia)]] <- df_gap
      
      # Calcular MSPE Ratio (Post / Pre) para inferencia
      # Esto penaliza a los placebos con mal ajuste pre-tratamiento
      gap_pre <- gap[rownames(gap) < periodo_tratamiento]
      gap_post <- gap[rownames(gap) >= periodo_tratamiento]
      mspe_pre <- mean(gap_pre^2)
      mspe_post <- mean(gap_post^2)
      
      lista_mspe_ratio[[paste0("c", ciudad_ficticia)]] <- data.frame(
        city_id = ciudad_ficticia,
        mspe_ratio = mspe_post / mspe_pre
      )
    }
  }
  
  # Unir resultados
  df_resultados <- do.call(rbind, lista_brechas)
  df_ratios <- do.call(rbind, lista_mspe_ratio)
  
  return(list(gaps = df_resultados, ratios = df_ratios))
}

# ------------------------------
# 7.2 Análisis de placebos para GANANCIAS
# ------------------------------

# Definir predictores (mismos que en el modelo principal)
preds_rev <- c("drivers_active", "avg_income_per_hour", "total_trips", "accidents_std")

# Ejecutar placebos
res_rev <- correr_placebos("log_revenue", preds_rev)

# Unir con fechas para graficar
plot_data_rev <- res_rev$gaps %>%
  left_join(cs_data %>% select(month_number, date_converted) %>% distinct(), 
            by = "month_number")

# Gráfica de Placebos (Spaghetti Plot)
# Todas las líneas grises son placebos
# La línea azul es la Ciudad 8 (tratada real)
plot_placebo_rev <- ggplot(plot_data_rev, 
                           aes(x = date_converted, y = gap, group = city_id)) +
  # Líneas de placebos en gris
  geom_line(data = subset(plot_data_rev, city_id != 8), 
            color = "grey80", alpha = 0.5) +
  # Línea de la ciudad tratada en azul fuerte
  geom_line(data = subset(plot_data_rev, city_id == 8), 
            color = "darkblue", size = 1.2) +
  geom_vline(xintercept = as.numeric(treatment_date), linetype = "dashed") +
  geom_hline(yintercept = 0) +
  labs(title = "Test de Placebos: Ganancias (log)",
       subtitle = "Línea azul = Ciudad 8 (tratada) | Líneas grises = Placebos",
       y = "Efecto Estimado (Gap)", x = "Fecha") +
  theme_minimal()

print(plot_placebo_rev)

ggsave(
  filename = store_file("placebos_log_ganancias.png"),
  plot = plot_placebo_rev,
  width = 10,
  height = 6,
  dpi = 600
)

# ------------------------------
# 7.3 Calcular P-Values por período (Ganancias)
# ------------------------------
# Para cada mes post-tratamiento, calculamos la proporción de placebos
# con un efecto (en valor absoluto) igual o mayor al de la Ciudad 8

calcular_pvalues_por_periodo <- function(gaps_data, periodo_trat) {
  
  # Filtrar solo periodos post-tratamiento
  gaps_post <- gaps_data %>%
    filter(month_number >= periodo_trat)
  
  # Obtener periodos únicos
  periodos_unicos <- sort(unique(gaps_post$month_number))
  
  # Lista para almacenar resultados
  resultados_pval <- list()
  
  for(periodo in periodos_unicos) {
    # Datos de este período específico
    datos_periodo <- gaps_post %>%
      filter(month_number == periodo)
    
    # Gap de la ciudad tratada (8)
    gap_tratada <- datos_periodo$gap[datos_periodo$city_id == 8]
    
    # Gaps absolutos de todas las ciudades
    gaps_abs <- abs(datos_periodo$gap)
    gap_tratada_abs <- abs(gap_tratada)
    
    # Calcular p-value: proporción de gaps >= gap_tratada
    p_val <- sum(gaps_abs >= gap_tratada_abs) / length(gaps_abs)
    
    resultados_pval[[as.character(periodo)]] <- data.frame(
      month_number = periodo,
      p_value = p_val
    )
  }
  
  # Combinar resultados
  return(do.call(rbind, resultados_pval))
}

# Calcular p-values para Ganancias
pvalues_rev <- calcular_pvalues_por_periodo(res_rev$gaps, periodo_tratamiento)

print(head(pvalues_rev, 10))

# ------------------------------
# 7.4 Análisis de placebos para ACCIDENTES
# ------------------------------

# Definir predictores
preds_acc <- c("drivers_active", "avg_income_per_hour", "total_trips", "accidents_std")

# Ejecutar placebos
res_acc <- correr_placebos("accidents_std", preds_acc)

# Unir con fechas
plot_data_acc <- res_acc$gaps %>%
  left_join(cs_data %>% select(month_number, date_converted) %>% distinct(), 
            by = "month_number")

# Gráfica de Placebos
plot_placebo_acc <- ggplot(plot_data_acc, 
                           aes(x = date_converted, y = gap, group = city_id)) +
  # Líneas de placebos en gris
  geom_line(data = subset(plot_data_acc, city_id != 8), 
            color = "grey80", alpha = 0.5) +
  # Línea de la ciudad tratada en rojo fuerte
  geom_line(data = subset(plot_data_acc, city_id == 8), 
            color = "darkred", size = 1.2) +
  geom_vline(xintercept = as.numeric(treatment_date), linetype = "dashed") +
  geom_hline(yintercept = 0) +
  labs(title = "Test de Placebos: Accidentes",
       subtitle = "Línea roja = Ciudad 8 (tratada) | Líneas grises = Placebos",
       y = "Efecto Estimado (Gap)", x = "Fecha") +
  theme_minimal()

print(plot_placebo_acc)

ggsave(
  filename = store_file("placebos_accidentes.png"),
  plot = plot_placebo_acc,
  width = 10,
  height = 6,
  dpi = 600
)

# Calcular p-values para Accidentes
pvalues_acc <- calcular_pvalues_por_periodo(res_acc$gaps, periodo_tratamiento)

print(head(pvalues_acc, 10))

# ------------------------------
# 7.5 Crear tabla combinada de P-Values
# ------------------------------

# Unir ambos conjuntos de p-values
tabla_pvalues <- pvalues_rev %>%
  rename(P_Value_Ganancias = p_value) %>%
  left_join(
    pvalues_acc %>% rename(P_Value_Accidentes = p_value),
    by = "month_number"
  ) %>%
  # Agregar fecha legible
  left_join(
    cs_data %>% select(month_number, date_converted, year, month) %>% distinct(),
    by = "month_number"
  ) %>%
  mutate(
    Periodo = format(date_converted, "%Y-%m")
  ) %>%
  select(Periodo, P_Value_Ganancias, P_Value_Accidentes)

print(tabla_pvalues)

# ------------------------------
# 7.6 Exportar tabla de P-Values a LaTeX
# ------------------------------

latex_pvalues <- paste0(
  "\\begin{table}[htbp]\n",
  "\\centering\n",
  "\\caption{P-Values del Test de Placebos por Período Post-Tratamiento}\n",
  "\\label{tab:pvalues_placebos}\n",
  "\\begin{tabular}{lcc}\n",
  "\\hline\\hline\n",
  "Período & P-Value Ganancias (log) & P-Value Accidentes (std) \\\\\n",
  "\\hline\n"
)

for(i in 1:nrow(tabla_pvalues)) {
  latex_pvalues <- paste0(
    latex_pvalues,
    sprintf("%s & %.4f & %.4f \\\\\n", 
            tabla_pvalues$Periodo[i],
            tabla_pvalues$P_Value_Ganancias[i],
            tabla_pvalues$P_Value_Accidentes[i])
  )
}

latex_pvalues <- paste0(
  latex_pvalues,
  "\\hline\\hline\n",
  "\\end{tabular}\n",
  "\\vspace{0.2cm}\n\n",
  "\\begin{minipage}{0.9\\textwidth}\n",
  "\\small\n",
  "\\textit{Notas:} Los p-values representan la proporción de placebos con un efecto (en valor absoluto) ",
  "igual o mayor al efecto estimado para la Ciudad 8 (tratada) en cada período. ",
  "Valores más cercanos a 0 indican mayor significancia estadística del efecto estimado. ",
  "Un p-value < 0.05 sugiere que el efecto observado es poco probable bajo la hipótesis nula ",
  "de no efecto del tratamiento.\n",
  "\\end{minipage}\n",
  "\\end{table}\n"
)

output_file_pvalues <- store_file("tabla_pvalues_placebos.tex")
if(file.exists(output_file_pvalues)) file.remove(output_file_pvalues)
writeLines(latex_pvalues, output_file_pvalues)

# ============================================================
# FIN DEL ANÁLISIS
# ============================================================
# Resultados generados:
# - Gráficas descriptivas (3 archivos PNG)
# - Tabla de balance de predictores (consola)
# - Comparación de pesos Abadie vs Regresión (consola)
# - Tabla de pesos para accidentes (LaTeX)
# - Gráfica de control sintético para accidentes (PNG)
# - Gráficas de efectos (gaps) combinadas (PNG)
# - Tabla de comparación RMSPE (LaTeX)
# - Gráficas de test de placebos (2 archivos PNG)
# - Tabla de p-values por período (LaTeX)
# ============================================================


### Nota: Se usó inteligencia artificial para la generación de tablas en LaTex, la función correr_placebos y para estructurar y comentar el código.
