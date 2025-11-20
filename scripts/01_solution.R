# ============================================================
# 01_solution.R - Análisis DiD con Efectos Dinámicos
# ============================================================
# 
# Descripción:
# Este script realiza un análisis de Diferencias en Diferencias (DiD) 
# con efectos dinámicos utilizando tres enfoques:
# 1. TWFE (Two-Way Fixed Effects) estático
# 2. TWFE dinámico (Event Study)
# 3. Callaway-Sant'Anna (robusto a heterogeneidad de efectos)
#
# Estructura:
# - Sección 1: Configuración y carga de datos
# - Sección 2: Modelos TWFE estáticos
# - Sección 3: Descomposición de Bacon
# - Sección 4: Modelo TWFE dinámico (Event Study)
# - Sección 5: Modelo Callaway-Sant'Anna
# - Sección 6: Tabla comparativa de modelos dinámicos
# ============================================================

# ------------------------------
# 1. CONFIGURACIÓN Y CARGA DE DATOS
# ------------------------------

# Cargar configuración base (paquetes, rutas, funciones auxiliares)
source(here("scripts","00_config.R"))

# Construir ruta al archivo de datos
data_path <- file.path(dirname(script_dir), "datasets", "Empresas_Sim.dta")

# Importar datos desde Stata
empresas_data <- read_dta(data_path)

# Explorar estructura de los datos (opcional, descomentar si necesario)
# glimpse(empresas_data)
# summary(empresas_data)


# ------------------------------
# 2. MODELOS TWFE ESTÁTICOS
# ------------------------------
# Estos modelos asumen un efecto de tratamiento constante en el tiempo
# y utilizan efectos fijos de unidad (id) y tiempo (year)

# Modelo 1: Efecto del tratamiento sobre la variable de resultado y_1
# Especificación: y_1_it = β*treat_it + α_i + λ_t + ε_it
# - Errores estándar: agrupados a nivel de municipio (muni)
mod1 <- feols(y_1 ~ treat | id + year, data = empresas_data, cluster = "muni")

# Modelo 2: Efecto del tratamiento sobre la variable de resultado y_2
# Especificación: y_2_it = β*treat_it + α_i + λ_t + ε_it
# - Errores estándar: agrupados a nivel de municipio (muni)
mod2 <- feols(y_2 ~ treat | id + year, data = empresas_data, cluster = "muni")

# Mostrar resúmenes en consola
summary(mod1)
summary(mod2)

# Exportar resultados a LaTeX para su uso en documentos

# Tabla Modelo 1
etable(mod1,
       file = store_file("tabla_modelo1.tex"),
       title = "Modelo 1: Efecto del tratamiento sobre y_1",
       dict = c("treat" = "Tratamiento"),
       fitstat = c("n", "r2", "ar2"),
       digits = 3,
       digits.stats = 3,
       se.below = TRUE,
       notes = c("Errores estándar agrupados a nivel de municipio entre paréntesis.",
                 "* p<0.1, ** p<0.05, *** p<0.01"),
       replace = TRUE
)

# Tabla Modelo 2
etable(mod2,
       file = store_file("tabla_modelo2.tex"),
       title = "Modelo 2: Efecto del tratamiento sobre y_2",
       dict = c("treat" = "Tratamiento"),
       fitstat = c("n", "r2", "ar2"),
       digits = 3,
       digits.stats = 3,
       se.below = TRUE,
       notes = c("Errores estándar agrupados a nivel de municipio entre paréntesis.",
                 "* p<0.1, ** p<0.05, *** p<0.01"),
       replace = TRUE
)



# ------------------------------
# 3. DESCOMPOSICIÓN DE BACON
# ------------------------------
# La descomposición de Bacon (2021) descompone el estimador TWFE
# en comparaciones 2x2 ponderadas, útil para identificar problemas
# de heterogeneidad de efectos y bad controls

# Realizar descomposición de Bacon para el Modelo 2
bd <- bacon(y_2 ~ treat,
            data    = empresas_data,
            id_var  = "id",
            time_var= "year")

# Mostrar resultados
print(bd)


# ------------------------------
# 4. MODELO TWFE DINÁMICO (EVENT STUDY)
# ------------------------------
# Este modelo permite que los efectos del tratamiento varíen
# según el tiempo transcurrido desde la intervención
# Especificación: y_it = Σ_k β_k * 1{t - g_i = k} + α_i + λ_t + ε_it
# Crear variable de tiempo relativo al tratamiento
# rel_time = t - g + 1, donde:
# - t: año actual
# - g: año de tratamiento (treat_date)
# - El "+1" ajusta la indexación
empresas_data <- empresas_data %>%
  mutate(
    rel_time = year - treat_date + 1
  )

# Estimar modelo event study
# i(rel_time, ref = -1): crea dummies para cada periodo relativo
# ref = -1: normaliza el periodo pre-tratamiento inmediato a 0
# Esto permite interpretar los coeficientes como desviaciones del periodo base
est_event <- feols(
  y_2 ~ i(rel_time, ref = -1) | id + year,
  data    = empresas_data,
  cluster = ~ id  # Errores estándar agrupados a nivel de firma
)

# Mostrar resumen
summary(est_event)

# Exportar tabla a LaTeX
etable(est_event,
       file = store_file("tabla_event_study_modelo2.tex"),
       title = "Event Study Dinámico (Modelo 2): Efectos del tratamiento por tiempo relativo",
       dict = c("rel_time" = "Tiempo relativo"),
       fitstat = c("n", "r2", "ar2"),
       digits = 4,
       digits.stats = 3,
       se.below = TRUE,
       notes = c("Errores estándar agrupados a nivel de firma entre paréntesis.",
                 "Periodo de referencia: k = -1 (un periodo antes del tratamiento)",
                 "* p<0.1, ** p<0.05, *** p<0.01"),
       replace = TRUE
)

# ----- Preparar datos para visualización -----

# Extraer coeficientes, errores estándar e intervalos de confianza
event_df <- tidy(est_event, conf.int = TRUE) %>%
  filter(grepl("^rel_time::", term)) %>%
  mutate(
    k = as.integer(sub("rel_time::", "", term)),  # Extraer valor de k
    type = "TWFE"
  ) %>%
  arrange(k)

# ----- Calcular perfil teórico γ_k(w) -----
# Bajo un modelo de efectos lineales constantes, esperamos que
# δ_k = (k+1) * μ̄ para k ≥ 0
# Estimamos μ̄ usando solo los periodos post-tratamiento

# Filtrar solo periodos post-tratamiento (k ≥ 0)
pos_k <- event_df %>% filter(k >= 0)

# Estimar μ̄ (pendiente del efecto acumulado)
# Regresión: δ_k = (k+1) * μ̄ (sin intercepto)
mu_bar_hat <- coef(
  lm(estimate ~ I(k + 1) - 1, data = pos_k)
)[[1]]


# Calcular valores teóricos γ_k para comparación
gamma_df <- event_df %>%
  mutate(
    gamma = ifelse(k < 0, 0, (k + 1) * mu_bar_hat)  # γ_k = 0 para k < 0
  )

# Consolidar datos para el gráfico
plot_df <- event_df %>%
  select(k, estimate, conf.low, conf.high) %>%
  mutate(series = "TWFE") %>%
  left_join(
    gamma_df %>% select(k, gamma) %>% rename(gamma_theo = gamma),
    by = "k"
  )

# ----- Gráfico del Event Study -----
# Visualiza los efectos dinámicos estimados (δ̂_k) vs el perfil teórico (γ_k)
# La línea roja muestra el patrón esperado bajo efectos lineales constantes

plot_event <- ggplot() +
  # Línea de referencia en cero
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  
  # Intervalos de confianza de las estimaciones TWFE
  geom_errorbar(
    data = event_df,
    aes(x = k, ymin = conf.low, ymax = conf.high),
    width = 0.2,
    color = "black"
  ) +
  
  # Puntos de las estimaciones TWFE
  geom_point(
    data = event_df,
    aes(x = k, y = estimate),
    color = "black",
    size = 2
  ) +
  
  # Línea teórica γ_k(w) (perfil esperado)
  geom_line(
    data = gamma_df,
    aes(x = k, y = gamma),
    color = "red",
    linewidth = 0.8
  ) +
  
  # Puntos de la línea teórica
  geom_point(
    data = gamma_df,
    aes(x = k, y = gamma),
    color = "red",
    size = 2
  ) +
  
  # Etiquetas y tema
  labs(
    x = "Tiempo relativo al tratamiento (k)",
    y = "Efecto estimado",
    title = "Event Study Dinámico (Modelo 2)",
    subtitle = "Puntos negros = estimaciones TWFE | Línea roja = perfil teórico bajo efectos constantes"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 10),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 12)
  )

# Mostrar gráfico en pantalla
print(plot_event)

# Guardar gráfico en alta resolución
ggsave(
  filename = store_file("event_study_modelo2.png"),
  plot = plot_event,
  width = 10,
  height = 6,
  dpi = 600  # Alta resolución para publicaciones
)


# ------------------------------
# 5. MODELO CALLAWAY-SANT'ANNA (2021)
# ------------------------------
# Método robusto a heterogeneidad de efectos de tratamiento
# Ventajas sobre TWFE:
# - No sufre de "negative weighting" problem
# - Permite heterogeneidad en efectos de tratamiento por grupo y tiempo
# - Usa solo comparaciones válidas (no usa already-treated como controls)

# Estimar ATT(g,t) para cada grupo g y tiempo t
# att_gt calcula el efecto promedio del tratamiento para cada cohorte
cs_dyn <- att_gt(
  yname = "y_2",                      # Variable de resultado
  tname = "year",                     # Variable de tiempo
  idname = "id",                      # Identificador de unidad
  gname = "treat_date",               # Fecha de inicio del tratamiento
  data = empresas_data,
  control_group = "notyettreated",   # Grupo de control: no tratados aún
  anticipation = 0,                  # Sin efectos de anticipación
  est_method = "reg"                 # Método: regresión con efectos fijos
)

# Mostrar resultados por grupo-tiempo
summary(cs_dyn)

# Agregar efectos dinámicos (combinar ATT por tiempo relativo al tratamiento)
# type = "dynamic": agrega por periodos desde el tratamiento
cs_dyn_agg <- aggte(cs_dyn, type = "dynamic")

summary(cs_dyn_agg)

# Extraer coeficientes agregados para visualización
cs_df <- data.frame(
  k = cs_dyn_agg$egt,              # Tiempo relativo (event time)
  estimate = cs_dyn_agg$att.egt,   # ATT estimado
  se = cs_dyn_agg$se.egt           # Error estándar
) %>%
  mutate(
    conf.low = estimate - 1.96 * se,   # Límite inferior IC 95%
    conf.high = estimate + 1.96 * se   # Límite superior IC 95%
  )

# ----- Gráfico de efectos dinámicos Callaway-Sant'Anna -----

plot_cs <- ggplot(cs_df, aes(x = k, y = estimate)) +
  # Línea de referencia en cero
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  
  # Intervalos de confianza al 95%
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    width = 0.2,
    color = "darkblue"
  ) +
  
  # Puntos de las estimaciones
  geom_point(
    color = "darkblue",
    size = 3
  ) +
  
  # Línea conectando los puntos
  geom_line(
    color = "darkblue",
    linewidth = 0.6
  ) +
  
  # Etiquetas
  labs(
    x = "Tiempo relativo al tratamiento (k)",
    y = "Efecto estimado (ATT)",
    title = "Efectos Dinámicos: Callaway-Sant'Anna (Modelo 2)",
    subtitle = "Estimador robusto a heterogeneidad de efectos de tratamiento"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 10),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 12)
  )

# Mostrar gráfico en pantalla
print(plot_cs)

# Guardar en formato PDF (vectorial, mejor para LaTeX/Overleaf)
ggsave(
  filename = store_file("callaway_santanna_modelo2.pdf"),
  plot = plot_cs,
  width = 10,
  height = 6,
  device = "pdf"
)

# Guardar en PNG de alta resolución (alternativa)
ggsave(
  filename = store_file("callaway_santanna_modelo2.png"),
  plot = plot_cs,
  width = 10,
  height = 6,
  dpi = 600
)


# ------------------------------
# 6. TABLA COMPARATIVA: TWFE vs CALLAWAY-SANT'ANNA
# ------------------------------
# Compara lado a lado los efectos dinámicos de ambos métodos
# para identificar diferencias debidas a problemas de especificación
# ----- Preparar datos de TWFE -----
twfe_table <- event_df %>%
  select(k, estimate, std.error, p.value) %>%
  mutate(
    # Asignar niveles de significancia estadística
    sig = case_when(
      p.value < 0.01 ~ "***",
      p.value < 0.05 ~ "**",
      p.value < 0.1 ~ "*",
      TRUE ~ ""
    )
  )

# ----- Preparar datos de Callaway-Sant'Anna -----
cs_table <- cs_df %>%
  mutate(
    # Calcular p-values usando aproximación normal
    p.value = 2 * (1 - pnorm(abs(estimate / se))),
    
    # Asignar niveles de significancia
    sig = case_when(
      p.value < 0.01 ~ "***",
      p.value < 0.05 ~ "**",
      p.value < 0.1 ~ "*",
      TRUE ~ ""
    )
  )

# Obtener todos los periodos relativos presentes en ambos modelos
all_k <- sort(unique(c(twfe_table$k, cs_table$k)))

# Iniciar tabla LaTeX
# ----- Construir tabla LaTeX manualmente -----

# Encabezado de la tabla
latex_table <- paste0(
  "\\begin{table}[htbp]\n",
  "\\centering\n",
  "\\caption{Comparación de Modelos Dinámicos: TWFE vs Callaway-Sant'Anna (Modelo 2)}\n",
  "\\label{tab:comparacion_dinamicos}\n",
  "\\begin{tabular}{lcc}\n",
  "\\hline\\hline\n",
  "Tiempo relativo & TWFE Dinámico & Callaway-Sant'Anna \\\\\n",
  "\\hline\n"
)

# Iterar sobre cada periodo relativo k
for(k_val in all_k) {
  # Extraer fila correspondiente de cada modelo
  twfe_row <- twfe_table %>% filter(k == k_val)
  cs_row <- cs_table %>% filter(k == k_val)
  
  # Formatear valores de TWFE (coeficiente y error estándar)
  if(nrow(twfe_row) > 0) {
    twfe_coef <- sprintf("%.4f%s", twfe_row$estimate, twfe_row$sig)
    twfe_se <- sprintf("(%.4f)", twfe_row$std.error)
  } else {
    twfe_coef <- "---"
    twfe_se <- ""
  }
  
  # Formatear valores de Callaway-Sant'Anna
  if(nrow(cs_row) > 0) {
    cs_coef <- sprintf("%.4f%s", cs_row$estimate, cs_row$sig)
    cs_se <- sprintf("(%.4f)", cs_row$se)
  } else {
    cs_coef <- "---"
    cs_se <- ""
  }
  
  # Agregar fila al string LaTeX
  # Primera línea: k y coeficientes
  # Segunda línea: espacios y errores estándar
  latex_table <- paste0(
    latex_table,
    sprintf("$k = %d$ & %s & %s \\\\\n", k_val, twfe_coef, cs_coef),
    sprintf(" & %s & %s \\\\\n", twfe_se, cs_se)
  )
}

# Agregar estadísticas de ajuste y notas al pie
latex_table <- paste0(
  latex_table,
  "\\hline\n",
  sprintf("Observaciones & %d & %d \\\\\n", 
          nobs(est_event), 
          nrow(empresas_data)),
  sprintf("R$^2$ & %.3f & --- \\\\\n", 
          r2(est_event)),
  "\\hline\\hline\n",
  "\\end{tabular}\n",
  "\\vspace{0.2cm}\n\n",
  "\\begin{minipage}{0.9\\textwidth}\n",
  "\\small\n",
  "\\textit{Notas:} Errores estándar entre paréntesis. ",
  "TWFE: Errores estándar agrupados a nivel de firma; periodo de referencia $k = -1$. ",
  "C-S: Callaway-Sant'Anna, robusto a heterogeneidad de efectos de tratamiento. ",
  "Significancia: * $p<0.1$, ** $p<0.05$, *** $p<0.01$.\n",
  "\\end{minipage}\n",
  "\\end{table}\n"
)

# ----- Guardar archivo LaTeX -----

output_file <- store_file("tabla_comparativa_dinamicos_manual.tex")

# Eliminar archivo existente para evitar acumulación de tablas
if(file.exists(output_file)) {
  file.remove(output_file)
}

# Escribir nueva tabla
writeLines(latex_table, output_file)

## Se usó IA para comentar el código y para calcular el miu y para la construcción de tablas de salida en LaTex
