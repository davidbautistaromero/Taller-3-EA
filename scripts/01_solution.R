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


# ============================================================
# Modelos de efectos fijos
# ============================================================

# Modelo 1: Efecto de tratamiento sobre y_1
mod1 <- feols(y_1 ~ treat | id + year, data = empresas_data, cluster = "muni")

# Modelo 2: Efecto de tratamiento sobre y_2
mod2 <- feols(y_2 ~ treat | id + year, data = empresas_data, cluster = "muni")

# Resumen de los modelos
summary(mod1)
summary(mod2)

# ============================================================
# Exportar resultados a LaTeX
# ============================================================

# Tabla para Modelo 1 usando etable (compatible con feols)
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

# Tabla para Modelo 2 usando etable (compatible con feols)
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
