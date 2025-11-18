# ============================================================
# 01_solution.R - Importación y análisis de datos Empresas_Sim
# ============================================================

# Cargar configuración base
source(here("scripts","00_config.R"))

# Importar datos de Empresas_Sim.dta
# Ruta al archivo de datos
data_path <- file.path(dirname(script_dir), "datasets", "Empresas_Sim.dta")

# Importar los datos usando haven
empresas_data <- read_dta(data_path)

