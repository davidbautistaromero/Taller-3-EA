# ============================================================
# 03_solution.R - Análisis de Datos de Consumo de Energía
# ============================================================
#

# ------------------------------
# 1. CONFIGURACIÓN Y CARGA DE DATOS
# ------------------------------

# Cargar configuración base (paquetes, rutas, funciones auxiliares)
source(here("scripts","00_config.R"))

# Construir ruta al archivo de datos
data_path <- file.path(dirname(script_dir), "datasets", "ito-energy.dta")

# Importar datos desde Stata
ito_energy_data <- read_dta(data_path) %>%
  as.data.frame()



ito_energy_data <- ito_energy_data %>%
  mutate(
    treatment_status = ifelse(dynamic_pricing == 1, "Treated (Accepted)", "Untreated"),
    group_assignment = ifelse(incentive == 1, "With Incentive", "Without Incentive")
  )

# --- Figure i: Expected Savings for the Group WITHOUT Incentives ---

# Filter data for No Incentive group
data_no_incentive <- ito_energy_data %>% filter(incentive == 0)
data_no_incentive_treated <- data_no_incentive %>% filter(dynamic_pricing == 1)

plot_no_incentive <- ggplot() +
  # Histogram for the Total Group (No Incentive)
  geom_histogram(data = data_no_incentive, 
                 aes(x = expected_savings, fill = "Total Group"), 
                 alpha = 0.5, position = "identity", bins = 30, color = "black") +
  # Histogram for the Treated Subgroup (No Incentive & Accepted Dynamic Pricing)
  geom_histogram(data = data_no_incentive_treated, 
                 aes(x = expected_savings, fill = "Treated Subgroup"), 
                 alpha = 0.6, position = "identity", bins = 30, color = "black") +
  scale_fill_manual(name = "Legend", values = c("Total Group" = "gray70", "Treated Subgroup" = "blue")) +
  labs(
    title = "Expected Savings Distribution (No Incentive Group)",
    subtitle = "Comparison: Total Assigned vs. Actually Treated",
    x = "Expected Savings (Yen)",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(legend.position = "top")

# --- Figure ii: Expected Savings for the Group WITH Incentives ---

# Filter data for Incentive group
data_incentive <- ito_energy_data %>% filter(incentive == 1)
data_incentive_treated <- data_incentive %>% filter(dynamic_pricing == 1)

plot_incentive <- ggplot() +
  # Histogram for the Total Group (With Incentive)
  geom_histogram(data = data_incentive, 
                 aes(x = expected_savings, fill = "Total Group"), 
                 alpha = 0.5, position = "identity", bins = 30, color = "black") +
  # Histogram for the Treated Subgroup (With Incentive & Accepted Dynamic Pricing)
  geom_histogram(data = data_incentive_treated, 
                 aes(x = expected_savings, fill = "Treated Subgroup"), 
                 alpha = 0.6, position = "identity", bins = 30, color = "black") +
  scale_fill_manual(name = "Legend", values = c("Total Group" = "gray70", "Treated Subgroup" = "red")) +
  labs(
    title = "Expected Savings Distribution (Incentive Group)",
    subtitle = "Comparison: Total Assigned vs. Actually Treated",
    x = "Expected Savings (Yen)",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(legend.position = "top")

# ------------------------------
# 2. GUARDAR GRÁFICAS
# ------------------------------

# Construir ruta a la carpeta stores
stores_path <- file.path(dirname(script_dir), "stores")

# Crear carpeta stores si no existe (por precaución)
if (!dir.exists(stores_path)) {
  dir.create(stores_path, recursive = TRUE)
}

# Guardar gráfica del grupo sin incentivo
ggsave(
  filename = file.path(stores_path, "expected_savings_no_incentive.png"),
  plot = plot_no_incentive,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Guardar gráfica del grupo con incentivo
ggsave(
  filename = file.path(stores_path, "expected_savings_with_incentive.png"),
  plot = plot_incentive,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# --- Display the plots ---
print(plot_no_incentive)
print(plot_incentive)
