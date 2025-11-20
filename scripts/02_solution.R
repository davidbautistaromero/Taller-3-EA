# ============================================================
# 02_solution.R - Análisis Control Sintético
# ============================================================
# Cargar configuración base (paquetes, rutas, funciones auxiliares)
source(here("scripts","00_config.R"))

# Construir ruta al archivo de datos
data_path <- file.path(dirname(script_dir), "datasets", "CS_data.dta")

# Importar datos desde Stata
cs_data <- read_dta(data_path)

# ------------------------------
# Conversión de fecha mensual de Stata
# ------------------------------
# En Stata, las fechas mensuales (%tm) se almacenan como número de meses
# desde enero de 1960 (mes 0). Por ejemplo:
# - Enero 1960 = 0
# - Enero 2018 = 696 (58 años * 12 meses)
# - Febrero 2018 = 697

# Convertir la columna date de formato Stata mensual a fecha de R
cs_data <- cs_data %>%
  mutate(
    # Crear fecha: añadir los meses a la fecha base (1960-01-01)
    date_converted = as.Date("1960-01-01") + months(date),
    
    # Extraer año y mes como variables separadas (útil para análisis)
    year = year(date_converted),
    month = month(date_converted),
    
    # Crear variable año-mes en formato texto (ej: "2018-01")
    year_month = format(date_converted, "%Y-%m"),
    
    log_revenue = log(revenue)
  )



# Definir fecha de tratamiento: Abril 2024
treatment_date <- as.Date("2024-04-01")

# ------------------------------
# Gráfica: Evolución de ganancias
# ------------------------------

plot_a <- ggplot(cs_data, aes(x = date_converted, y = revenue, group = city_id)) +
  # Dibujamos primero las ciudades de control en gris y con transparencia
  geom_line(data = subset(cs_data, city_id != 8), 
            color = "grey70", alpha = 0.6, size = 0.5) +
  # Dibujamos la ciudad tratada (Ciudad 8) en un color destacado (ej. azul o rojo)
  geom_line(data = subset(cs_data, city_id == 8), 
            color = "darkblue", size = 1.2) +
  # Línea vertical indicando el inicio del tratamiento
  geom_vline(xintercept = as.numeric(treatment_date), linetype = "dashed", color = "black") +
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

# Mostrar gráfico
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
# Gráfica: Evolución de log(ganancias)
# ------------------------------

plot_b <- ggplot(cs_data, aes(x = date_converted, y = log_revenue, group = city_id)) +
  # Dibujamos primero las ciudades de control en gris y con transparencia
  geom_line(data = subset(cs_data, city_id != 8), 
            color = "grey70", alpha = 0.6, size = 0.5) +
  # Dibujamos la ciudad tratada (Ciudad 8) en un color destacado (ej. azul o rojo)
  geom_line(data = subset(cs_data, city_id == 8), 
            color = "darkblue", size = 1.2) +
  # Línea vertical indicando el inicio del tratamiento
  geom_vline(xintercept = as.numeric(treatment_date), linetype = "dashed", color = "black") +
  # Etiquetas y tema
  labs(
    title = "Evolución del Logaritmo de las Ganancias de la Empresa por Ciudad",
    subtitle = "Comparación Ciudad 8 vs. Grupo de Control",
    x = "Fecha",
    y = "Log(Ganancias)",
    caption = "Línea punteada indica el inicio del tratamiento (Abril 2024)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Mostrar gráfico
print(plot_b)

# Guardar gráfico en stores
ggsave(
  filename = store_file("evolucion_log_ganancias_ciudad8.png"),
  plot = plot_b,
  width = 10,
  height = 6,
  dpi = 600
)

# ------------------------------
# Gráfica: Evolución de accidentes estandarizados
# ------------------------------

plot_c <- ggplot(cs_data, aes(x = date_converted, y = accidentes_std, group = city_id)) +
  # Dibujamos primero las ciudades de control en gris y con transparencia
  geom_line(data = subset(cs_data, city_id != 8), 
            color = "grey70", alpha = 0.6, size = 0.5) +
  # Dibujamos la ciudad tratada (Ciudad 8) en un color destacado (ej. azul o rojo)
  geom_line(data = subset(cs_data, city_id == 8), 
            color = "darkblue", size = 1.2) +
  # Línea vertical indicando el inicio del tratamiento
  geom_vline(xintercept = as.numeric(treatment_date), linetype = "dashed", color = "black") +
  # Etiquetas y tema
  labs(
    title = "Evolución de Accidentes Estandarizados por Ciudad",
    subtitle = "Comparación Ciudad 8 vs. Grupo de Control",
    x = "Fecha",
    y = "Accidentes Estandarizados",
    caption = "Línea punteada indica el inicio del tratamiento (Abril 2024)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Mostrar gráfico
print(plot_c)

# Guardar gráfico en stores
ggsave(
  filename = store_file("evolucion_accidentes_std_ciudad8.png"),
  plot = plot_c,
  width = 10,
  height = 6,
  dpi = 600
)
