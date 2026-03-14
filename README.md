# ddm-mcmc-abi-completeness
Experimental evaluation of Death Distribution Methods under simulated demographic scenarios, integrating Monte Carlo simulation, Bayesian inference (MCMC) and a bio-inspired genetic algorithm for robust completeness estimation in vital registration systems.



# ============================================================
# Parte 0 — Configuración del toolchain Stan (Mac fix)
# ------------------------------------------------------------
# OBJETIVO:
# Evitar crash de RStudio al compilar modelos Stan debido
# al uso del make antiguo (3.81) en macOS.
#
# SOLUCIÓN:
# Forzar uso de GNU Make moderno (gmake) instalado vía Homebrew.
#
# NOTA:
# Este bloque debe ejecutarse UNA sola vez al inicio del script.
# ============================================================

Sys.setenv(MAKE = "gmake")

if (!requireNamespace("cmdstanr", quietly = TRUE)) {
  install.packages("cmdstanr")
}

library(cmdstanr)

print("Parte 0 OK — Toolchain Stan configurado (gmake).")



# ============================================================
# Parte 1 — Carga controlada de paquetes y verificación
# - Se define el conjunto mínimo de paquetes.
# - Se instala solo si no está disponible.
# - Se carga solo si no está ya cargado.
# - Se verifica que todos estén correctamente activos.
# ============================================================

# 1) Define la lista mínima de paquetes del prototipo
pkgs <- c(
  "here",
  "data.table",
  "dplyr",
  "tidyr",
  "ggplot2",
  "nimble",
  "GA"
)

# 2) Instalación condicional (solo si falta)
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, dependencies = TRUE)
  }
}

# 3) Carga condicional (solo si no está cargado)
for (p in pkgs) {
  if (!paste0("package:", p) %in% search()) {
    library(p, character.only = TRUE)
  }
}

# 4) CHECK: confirmar que todos los paquetes estén disponibles
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_pkgs) > 0) {
  stop(
    "Error en la carga de paquetes. Revisar: ",
    paste(missing_pkgs, collapse = ", ")
  )
}

# 5) Registro de sesión para trazabilidad
sessionInfo()

print("Parte 1 OK — Paquetes cargados y verificados.")


# ============================================================
# Parte 2 — Creación y verificación de estructura del proyecto
# - Se definen carpetas clave del prototipo.
# - Se crean solo si no existen.
# - Se verifica que todas estén disponibles antes de avanzar.
# ============================================================

# 1) Definir estructura base del proyecto
dirs <- c(
  "R",
  "scripts",
  "outputs",
  "data",
  "stan_models"   # ← importante para Stan
)

# 2) Crear carpetas solo si no existen
for (d in dirs) {
  if (!dir.exists(d)) {
    dir.create(d)
  }
}

# 3) CHECK: verificar que todas las carpetas existan
missing_dirs <- dirs[!vapply(dirs, dir.exists, logical(1))]

if (length(missing_dirs) > 0) {
  stop(
    "Error en la creación de carpetas. Revisar: ",
    paste(missing_dirs, collapse = ", ")
  )
}

print("Parte 2 OK — Estructura de proyecto validada.")

# ============================================================
# Parte 3 — Esqueleto demográfico común (edades, sexos, tiempos)
# - Se definen grupos de edad quinquenales con clase abierta.
# - Se define el conjunto de sexos.
# - Se define el horizonte temporal mínimo (t1, t2).
# - Se valida consistencia básica de dimensiones.
# ============================================================

# 1) Definir grupos de edad quinquenales (con clase abierta 85+)
age_breaks <- seq(0, 85, by = 5)                  # 0,5,...,85
age_labels <- c(
  paste0(seq(0, 80, by = 5), "-", seq(4, 84, by = 5)),
  "85+"
)

# 2) Definir sexos (H: hombres, M: mujeres)
sex_levels <- c("H", "M")

# 3) Definir dos tiempos (t1, t2) para DDM
time_points <- c("t1", "t2")

# 4) CHECK: validaciones mínimas del esqueleto
stopifnot(
  length(age_breaks) == length(age_labels),  # mismos cortes que etiquetas
  tail(age_breaks, 1) == 85,                 # clase abierta en 85+
  all(sex_levels %in% c("H", "M")),           # etiquetas esperadas
  length(time_points) == 2                    # dos puntos temporales
)

# 5) Confirmación resumida
list(
  n_age_groups = length(age_labels),
  age_last_group = tail(age_labels, 1),
  sex_levels = sex_levels,
  time_points = time_points
)

# ============================================================
# Parte 4 — Catálogo de escenarios canónicos (8)
# - Se define una tabla con los 8 escenarios.
# - Se especifican niveles cualitativos (bajo/moderado/alto).
# - Se explicita el patrón de migración y el tipo de subregistro.
# - Se valida que existan exactamente 8 escenarios y campos completos.
# ============================================================

scenarios <- data.frame(
  scenario_id = 1:8,
  name = c(
    "S1_Control_ideal",
    "S2_Migracion_alta_heaping_bajo",
    "S3_Heaping_alto_migracion_baja",
    "S4_Peor_caso_mig_alta_heaping_alto_subreg_edadSexo",
    "S5_Mig_alta_baja_natalidad_envejecimiento",
    "S6_Baja_mig_alta_natalidad_poblacion_joven",
    "S7_Transicion_fuerte_cambio_rapido",
    "S8_Regimen_maduro_subreg_edadSexo"
  ),
  # Régimen demográfico (cualitativo)
  fertility = c("moderada", "moderada", "moderada", "moderada", "baja", "alta", "alta", "baja"),
  mortality = c("moderada", "moderada", "moderada", "moderada", "moderada", "moderada", "alta", "baja"),
  aging_profile = c("suave", "suave", "suave", "suave", "marcado", "joven", "cambio_rapido", "marcado"),
  
  # Migración (cuando es alta: niños + jóvenes-adultos)
  migration_level = c("baja", "alta", "baja", "alta", "alta", "baja", "baja_moderada", "baja"),
  migration_pattern = c(
    "sin_migracion_relevante",
    "ninez_y_jovenes_adultos",
    "sin_migracion_relevante",
    "ninez_y_jovenes_adultos",
    "ninez_y_jovenes_adultos",
    "sin_migracion_relevante",
    "moderada_o_baja",
    "sin_migracion_relevante"
  ),
  
  # Errores de edad (heaping)
  heaping_level = c("bajo", "bajo", "alto", "alto", "bajo_moderado", "moderado", "bajo_moderado", "bajo"),
  heaping_digits = c(
    "0_y_5","0_y_5","0_y_5","0_y_5","0_y_5","0_y_5","0_y_5","0_y_5"
  ),
  
  # Subregistro
  underreporting_type = c(
    "global", "global", "global", "diferencial_U_shape_por_edad_y_sexo",
    "global", "global", "global", "diferencial_U_shape_por_edad_y_sexo"
  ),
  # Regla de c^true por sexo
  c_true_by_sex = c(
    "igual", "igual", "igual", "distinto",
    "igual", "igual", "igual", "distinto"
  ),
  stringsAsFactors = FALSE
)

# CHECK 1: deben existir exactamente 8 escenarios y IDs únicos 1..8
stopifnot(
  nrow(scenarios) == 8,
  all(scenarios$scenario_id == 1:8),
  length(unique(scenarios$name)) == 8
)

# CHECK 2: consistencia mínima (si migración es alta, patrón debe incluir niñez)
idx_mig_high <- which(scenarios$migration_level == "alta")
stopifnot(all(grepl("ninez", scenarios$migration_pattern[idx_mig_high])))

# Confirmación: mostrar tabla resumida
scenarios

# ============================================================
# Parte 5 — Definición de métodos DDM y ventanas candidatas W
# - Se fija el set de métodos baseline.
# - Se define un conjunto finito de ventanas quinquenales para evaluación/optimización.
# - Se valida que las ventanas sean coherentes con los grupos de edad definidos.
# ============================================================

# 1) Métodos DDM baseline
ddm_methods <- c("GGB", "SEG")

# 2) Ventanas candidatas W (en años)
W <- data.frame(
  w_id = 1:12,
  a_min = c(15,15,15,20,20,20,25,25,25,30,30,35),
  a_max = c(55,60,65,55,60,65,55,60,65,60,65,65)
)

# 3) CHECK: consistencia de ventanas
stopifnot(
  all(ddm_methods %in% c("GGB","SEG")),
  nrow(W) == 12,
  all(W$a_min < W$a_max),
  all(W$a_min %% 5 == 0),
  all(W$a_max %% 5 == 0),
  min(W$a_min) >= 0,
  max(W$a_max) <= 85
)

# 4) Confirmación
list(ddm_methods = ddm_methods, W = W)

# ============================================================
# Parte 6 — Especificación del generador y del patrón U-shape
# - Se define la estructura de salida esperada por réplica.
# - Se construye un perfil base U-shape por edad (normalizado).
# - Se valida coherencia dimensional.
# ============================================================

# 1) Perfil base por edad (U-shape normalizado entre 0 y 1)
#    Se construye mayor valor en extremos (0-4 y 85+)

age_midpoints <- seq(2.5, 87.5, by = 5)  # punto medio de cada quinquenio
center_age <- mean(age_midpoints)

u_age_profile <- ( (age_midpoints - center_age)^2 )
u_age_profile <- u_age_profile / max(u_age_profile)  # normalizar a [0,1]

# 2) Parámetros base por sexo (valores se fijarán por escenario después)
u_base <- c(H = NA, M = NA)
u_amp  <- c(H = NA, M = NA)

# 3) Estructura esperada de salida por réplica (solo nombres de campos)
generator_output_template <- list(
  P_true = NULL,
  D_true = NULL,
  P_obs  = NULL,
  D_obs  = NULL,
  c_true = NULL
)

# 4) CHECK: validaciones estructurales
stopifnot(
  length(u_age_profile) == length(age_labels),
  all(u_age_profile >= 0),
  max(u_age_profile) == 1,
  all(names(u_base) == sex_levels),
  all(names(u_amp) == sex_levels)
)

# 5) Confirmación resumida
list(
  n_age_groups = length(u_age_profile),
  U_shape_min = min(u_age_profile),
  U_shape_max = max(u_age_profile),
  template_fields = names(generator_output_template)
)

# ============================================================
# Parte 6 (parche) — Reescalamiento exacto del perfil U-shape
# - Se ajusta el perfil para que su mínimo sea 0 y su máximo sea 1.
# ============================================================

u_age_profile <- u_age_profile - min(u_age_profile)
u_age_profile <- u_age_profile / max(u_age_profile)

# CHECK: ahora debe quedar exactamente en [0,1]
stopifnot(
  min(u_age_profile) == 0,
  max(u_age_profile) == 1
)

list(U_shape_min = min(u_age_profile), U_shape_max = max(u_age_profile))


# ============================================================
# Parte 7 — Perfil de migración por edad (niñez + jóvenes-adultos)
# - Se construye un perfil por edad con dos componentes: niñez y jóvenes-adultos.
# - Se normaliza a [0,1] para facilitar escalamiento por escenario y por sexo.
# - Se valida que el perfil tenga picos en rangos esperados.
# ============================================================

# 1) Midpoints quinquenales ya definidos: age_midpoints
#    Se define un perfil suave con dos "jorobas" (mixture simple)

# Componente niñez (centrado cerca de 7.5 años: grupos 5-9, 10-14)
child_center <- 7.5
child_spread <- 7.5   # controla qué tan ancho es el efecto de niñez

# Componente jóvenes-adultos (centrado cerca de 27.5 años: 25-29, 30-34)
ya_center <- 27.5
ya_spread <- 10

child_component <- exp(-0.5 * ((age_midpoints - child_center) / child_spread)^2)
ya_component    <- exp(-0.5 * ((age_midpoints - ya_center) / ya_spread)^2)

m_age_profile <- child_component + ya_component

# 2) Reescalar exactamente a [0,1]
m_age_profile <- m_age_profile - min(m_age_profile)
m_age_profile <- m_age_profile / max(m_age_profile)

# 3) Parámetros por sexo (intensidad; se fijará por escenario)
m_amp <- c(H = NA, M = NA)

# 4) CHECKS: rango y picos en rangos plausibles
#    - perfil debe estar en [0,1]
#    - debe existir alta masa en niñez (<15) y en jóvenes-adultos (15-40)

stopifnot(
  min(m_age_profile) == 0,
  max(m_age_profile) == 1,
  length(m_age_profile) == length(age_labels),
  all(names(m_amp) == sex_levels)
)

# Chequeo de "picos": promedios por rangos deben ser mayores que fuera de rango
idx_child <- which(age_midpoints < 15)
idx_ya    <- which(age_midpoints >= 15 & age_midpoints <= 40)
idx_other <- which(age_midpoints > 40)

stopifnot(
  mean(m_age_profile[idx_child]) > mean(m_age_profile[idx_other]),
  mean(m_age_profile[idx_ya])    > mean(m_age_profile[idx_other])
)

# 5) Confirmación resumida
list(
  mig_min = min(m_age_profile),
  mig_max = max(m_age_profile),
  mean_child = mean(m_age_profile[idx_child]),
  mean_young_adult = mean(m_age_profile[idx_ya]),
  mean_other = mean(m_age_profile[idx_other])
)


# ============================================================
# Parte 8 — Espacio de edad simple y marcadores de heaping (0 y 5)
# - Se define la grilla de edad simple 0..85.
# - Se identifican edades preferenciales (terminadas en 0 o 5).
# - Se construye un indicador que luego será usado en simulación y MCMC.
# ============================================================

# 1) Grilla de edad simple (coherente con quinquenales y clase abierta 85+)
age_single <- 0:85

# 2) Identificar dígitos preferenciales para heaping
heap_digits <- c(0, 5)
is_heap_age <- (age_single %% 10) %in% heap_digits

# 3) Índices útiles
idx_heap <- which(is_heap_age)
idx_non_heap <- which(!is_heap_age)

# 4) CHECK: coherencia
stopifnot(
  min(age_single) == 0,
  max(age_single) == 85,
  all(heap_digits %in% 0:9),
  length(idx_heap) > 0,
  length(idx_non_heap) > 0,
  all(age_single[idx_heap] %% 10 %in% heap_digits)
)

# 5) Confirmación resumida
list(
  n_single_ages = length(age_single),
  n_heap_ages = length(idx_heap),
  heap_age_examples = head(age_single[idx_heap], 10)
)


# ============================================================
# Parte 9 — Operador de agregación edad simple → quinquenal
# - Se construye un vector que asigna cada edad simple a su grupo quinquenal.
# - Se valida que todos los grupos estén representados.
# ============================================================

# 1) Crear índice de grupo quinquenal para cada edad simple
age_group_index <- cut(
  age_single,
  breaks = c(seq(0, 85, by = 5), Inf),
  right = FALSE,
  labels = FALSE
)

# 2) CHECK: coherencia estructural
stopifnot(
  length(age_group_index) == length(age_single),
  min(age_group_index) == 1,
  max(age_group_index) == length(age_labels),
  length(unique(age_group_index)) == length(age_labels)
)

# 3) Confirmación resumida
table(age_group_index)


# ============================================================
# Parte 10 — Contrato de una réplica y plantilla de parámetros
# - Se define la estructura estándar (record) para una réplica.
# - Se define una plantilla de parámetros por escenario.
# - No se simula nada aún: solo se fija el "contrato" de datos.
# ============================================================

# 1) Estructura estándar por réplica (record de salida)
replicate_record_template <- list(
  meta = list(
    scenario_id = NA_integer_,
    replicate_id = NA_integer_,
    seed = NA_integer_
  ),
  truth = list(
    c_true = c(H = NA_real_, M = NA_real_)
  ),
  arrays = list(
    # Formato esperado: [edad_grupo, sexo, tiempo]
    P_true_q = NULL,
    D_true_q = NULL,
    P_obs_q  = NULL,
    D_obs_q  = NULL
  ),
  fine_age = list(
    # Formato esperado: [edad_simple, sexo, tiempo] (solo cuando se requiera)
    D_obs_single = NULL,
    D_corr_single = NULL
  )
)

# 2) Plantilla de parámetros por escenario (cualitativos → numéricos después)
scenario_params_template <- list(
  fertility = NA_character_,
  mortality = NA_character_,
  aging_profile = NA_character_,
  migration_level = NA_character_,
  heaping_level = NA_character_,
  underreporting_type = NA_character_,
  c_true_by_sex = NA_character_
)

# 3) CHECK: campos mínimos presentes
stopifnot(
  all(c("meta","truth","arrays","fine_age") %in% names(replicate_record_template)),
  all(c("scenario_id","replicate_id","seed") %in% names(replicate_record_template$meta)),
  all(names(replicate_record_template$truth$c_true) == sex_levels),
  all(c("P_true_q","D_true_q","P_obs_q","D_obs_q") %in% names(replicate_record_template$arrays))
)

# 4) Confirmación
list(
  record_fields = names(replicate_record_template),
  truth_fields = names(replicate_record_template$truth),
  array_fields = names(replicate_record_template$arrays),
  fine_fields  = names(replicate_record_template$fine_age),
  scenario_param_fields = names(scenario_params_template)
)


# ============================================================
# Parte 11a — Diccionario cualitativo→numérico (estructura)
# - Se definen listas con nombres de parámetros esperados.
# - No se fijan valores numéricos definitivos aún.
# - Se valida que los niveles declarados existan.
# ============================================================

levels_heaping <- c("bajo", "moderado", "alto", "bajo_moderado")
levels_migration <- c("baja", "baja_moderada", "alta")
levels_fertility <- c("baja", "moderada", "alta")
levels_mortality <- c("baja", "moderada", "alta")

param_map <- list(
  # Heaping: intensidad (probabilidad de declarar en 0/5 o masa desplazada)
  heaping = list(
    bajo = list(h_intensity = NA_real_),
    bajo_moderado = list(h_intensity = NA_real_),
    moderado = list(h_intensity = NA_real_),
    alto = list(h_intensity = NA_real_)
  ),
  
  # Migración: amplitud por sexo (multiplica m_age_profile)
  migration = list(
    baja = list(m_amp = c(H = NA_real_, M = NA_real_)),
    baja_moderada = list(m_amp = c(H = NA_real_, M = NA_real_)),
    alta = list(m_amp = c(H = NA_real_, M = NA_real_))
  ),
  
  # Subregistro: global o U-shape por edad; parámetros por sexo
  underreporting = list(
    global = list(c_level = c(H = NA_real_, M = NA_real_)),
    u_shape = list(u_base = c(H = NA_real_, M = NA_real_),
                   u_amp  = c(H = NA_real_, M = NA_real_))
  ),
  
  # Régimen demográfico: parámetros base para generar P y D (a definir)
  regime = list(
    fertility = list(baja = list(), moderada = list(), alta = list()),
    mortality = list(baja = list(), moderada = list(), alta = list()),
    aging_profile = list(suave = list(), marcado = list(), joven = list(), cambio_rapido = list())
  )
)

# CHECK: niveles presentes
stopifnot(
  all(levels_heaping %in% names(param_map$heaping)),
  all(levels_migration %in% names(param_map$migration)),
  all(c("global","u_shape") %in% names(param_map$underreporting)),
  all(levels_fertility %in% names(param_map$regime$fertility)),
  all(levels_mortality %in% names(param_map$regime$mortality))
)

# Confirmación
names(param_map)


# ============================================================
# Parte 11b — Valores numéricos iniciales del diccionario
# - Se fijan intensidades iniciales para heaping, migración y subregistro.
# - Los valores quedan en escalas [0,1] para ser interpretables.
# - Se valida que todos los parámetros numéricos estén en rangos plausibles.
# ============================================================

# 1) Heaping: intensidad en [0,1] (0 = sin heaping, 1 = heaping extremo)
#    Se interpreta como "fracción de masa susceptible a desplazarse hacia edades 0/5".
param_map$heaping$bajo$h_intensity         <- 0.05
param_map$heaping$bajo_moderado$h_intensity<- 0.10
param_map$heaping$moderado$h_intensity     <- 0.20
param_map$heaping$alto$h_intensity         <- 0.35

# 2) Migración: amplitud por sexo (escala relativa en [0,1])
#    Se interpreta como "intensidad neta" que multiplica el perfil m_age_profile.
#    En alta migración se permite mayor intensidad en H que en M (ajustable).
param_map$migration$baja$m_amp          <- c(H = 0.02, M = 0.02)
param_map$migration$baja_moderada$m_amp <- c(H = 0.05, M = 0.05)
param_map$migration$alta$m_amp          <- c(H = 0.10, M = 0.09)

# 3) Subregistro global: completitud base por sexo (c_level en (0,1])
#    En escenarios "igual" se usará el mismo valor para H y M.
param_map$underreporting$global$c_level <- c(H = 0.90, M = 0.90)

# 4) Subregistro U-shape: u(a,s) = u_base[s] + u_amp[s] * u_age_profile[a]
#    u(a,s) representa "tasa de subregistro" por edad y sexo, acotada a [0,1).
#    Se dejan valores moderados; en escenarios 4 y 8 se diferenciará por sexo.
param_map$underreporting$u_shape$u_base <- c(H = 0.05, M = 0.05)
param_map$underreporting$u_shape$u_amp  <- c(H = 0.20, M = 0.20)

# 5) CHECKS: rangos plausibles
h_vals <- vapply(param_map$heaping, function(x) x$h_intensity, numeric(1))
stopifnot(all(h_vals >= 0), all(h_vals <= 1))

m_vals <- do.call(rbind, lapply(param_map$migration, function(x) x$m_amp))
stopifnot(all(m_vals >= 0), all(m_vals <= 1))

c_global <- param_map$underreporting$global$c_level
stopifnot(all(c_global > 0), all(c_global <= 1))

u_base <- param_map$underreporting$u_shape$u_base
u_amp  <- param_map$underreporting$u_shape$u_amp
stopifnot(all(u_base >= 0), all(u_base < 1), all(u_amp >= 0), all(u_amp < 1))

# Chequeo adicional: u(a,s) no debe exceder 1 para ningún sexo
u_max_H <- u_base["H"] + u_amp["H"] * max(u_age_profile)
u_max_M <- u_base["M"] + u_amp["M"] * max(u_age_profile)
stopifnot(u_max_H < 1, u_max_M < 1)

# 6) Confirmación resumida
list(
  heaping_intensity = h_vals,
  migration_amp = param_map$migration,
  global_completeness = c_global,
  u_shape_u_base = u_base,
  u_shape_u_amp = u_amp,
  u_shape_u_max = c(H = u_max_H, M = u_max_M)
)

# ============================================================
# Parte 12 — Tabla de c_true por escenario y sexo
# - Se aplica la regla: igual por sexo salvo escenarios 4 y 8.
# - En 4 y 8 se fija diferencia por sexo (más realista).
# - Se valida coherencia con el catálogo de escenarios.
# ============================================================

# 1) Inicializar con completitud global base (igual para H y M)
c_true_table <- data.frame(
  scenario_id = scenarios$scenario_id,
  c_true_H = NA_real_,
  c_true_M = NA_real_
)

base_c <- param_map$underreporting$global$c_level

# 2) Asignar por defecto (igual)
c_true_table$c_true_H <- base_c["H"]
c_true_table$c_true_M <- base_c["M"]

# 3) Ajustar escenarios con c_true distinto por sexo (4 y 8)
#    Se fija una diferencia moderada (ajustable) manteniéndose en (0,1].
idx_diff <- which(scenarios$c_true_by_sex == "distinto")

c_true_table$c_true_H[idx_diff] <- 0.88
c_true_table$c_true_M[idx_diff] <- 0.92

# 4) CHECKS: coherencia básica
stopifnot(
  nrow(c_true_table) == 8,
  all(c_true_table$scenario_id == 1:8),
  all(c_true_table$c_true_H > 0 & c_true_table$c_true_H <= 1),
  all(c_true_table$c_true_M > 0 & c_true_table$c_true_M <= 1),
  all(c_true_table$c_true_H[idx_diff] != c_true_table$c_true_M[idx_diff]),
  all(c_true_table$c_true_H[-idx_diff] == c_true_table$c_true_M[-idx_diff])
)

# 5) Confirmación
c_true_table


# ============================================================
# Parte 13 — Operadores de subregistro (global vs U-shape)
# - Se define una función para construir completitud por edad y sexo.
# - Se valida que la completitud esté en (0,1] para todos los grupos de edad.
# - No se aplica aún a datos: solo se deja lista la lógica.
# ============================================================

# 1) Función: completitud global por edad (vector constante)
build_c_global <- function(c_sex, n_age_groups) {
  c(
    H = rep(c_sex["H"], n_age_groups),
    M = rep(c_sex["M"], n_age_groups)
  )
}

# 2) Función: completitud U-shape por edad y sexo
#    u(a,s) = u_base[s] + u_amp[s] * u_age_profile[a]
#    c(a,s) = 1 - u(a,s)
build_c_u_shape <- function(u_base, u_amp, u_age_profile) {
  u_H <- u_base["H"] + u_amp["H"] * u_age_profile
  u_M <- u_base["M"] + u_amp["M"] * u_age_profile
  c(
    H = 1 - u_H,
    M = 1 - u_M
  )
}

# 3) Construir ejemplos operativos (sin datos) para CHECKS
c_global_example <- build_c_global(
  c_sex = param_map$underreporting$global$c_level,
  n_age_groups = length(age_labels)
)

c_u_example <- build_c_u_shape(
  u_base = param_map$underreporting$u_shape$u_base,
  u_amp  = param_map$underreporting$u_shape$u_amp,
  u_age_profile = u_age_profile
)

# 4) CHECKS: rangos válidos y dimensiones esperadas
stopifnot(
  length(c_global_example) == 2 * length(age_labels),
  length(c_u_example) == 2 * length(age_labels),
  all(c_global_example > 0 & c_global_example <= 1),
  all(c_u_example > 0 & c_u_example <= 1)
)

# 5) Confirmación resumida
list(
  c_global_range = range(c_global_example),
  c_u_shape_range = range(c_u_example),
  c_u_shape_means = c(
    H = mean(c_u_example[1:length(age_labels)]),
    M = mean(c_u_example[(length(age_labels) + 1):(2*length(age_labels))])
  )
)

# ============================================================
# Parte 14 — Operador de heaping (edad simple)
# - Se define una función que desplaza una fracción de masa desde edades no-heaping
#   hacia edades terminadas en 0 o 5.
# - Se valida conservación de masa (suma total constante).
# - No se aplica aún a datos reales: solo se prueba con un vector sintético.
# ============================================================

# 1) Función: encontrar edad heaping más cercana (0 o 5) para una edad dada
nearest_heap_age <- function(a) {
  candidates <- c(floor(a/10)*10, floor(a/10)*10 + 5, ceiling(a/10)*10, ceiling(a/10)*10 + 5)
  candidates <- candidates[candidates >= 0 & candidates <= 85]
  candidates[which.min(abs(candidates - a))]
}

# 2) Función: aplicar heaping a un vector de conteos por edad simple
apply_heaping <- function(D_single, h_intensity, age_single, is_heap_age) {
  # Se trabaja en copia para no modificar el objeto original
  D_new <- D_single
  
  # Edades no-heaping desde donde se moverá masa
  idx_from <- which(!is_heap_age)
  
  # Para cada edad no-heaping, se mueve una fracción hacia la edad heaping más cercana
  for (i in idx_from) {
    a <- age_single[i]
    j_age <- nearest_heap_age(a)
    j <- which(age_single == j_age)
    
    move <- h_intensity * D_new[i]
    D_new[i] <- D_new[i] - move
    D_new[j] <- D_new[j] + move
  }
  
  D_new
}

# 3) Prueba sintética mínima (vector suave) para CHECKS
D_test <- rep(100, length(age_single))  # conteos constantes (solo para validar operador)
h_test <- param_map$heaping$moderado$h_intensity

D_heap <- apply_heaping(D_test, h_test, age_single, is_heap_age)

# 4) CHECKS: conservación de masa y aumento en edades heaping
stopifnot(
  abs(sum(D_heap) - sum(D_test)) < 1e-8,
  sum(D_heap[is_heap_age]) > sum(D_test[is_heap_age])
)

# 5) Confirmación resumida
list(
  h_used = h_test,
  total_before = sum(D_test),
  total_after  = sum(D_heap),
  heap_share_before = sum(D_test[is_heap_age]) / sum(D_test),
  heap_share_after  = sum(D_heap[is_heap_age]) / sum(D_heap)
)


# ============================================================
# Parte 15 — Estructura conceptual del modelo MCMC
# - Se define la estructura que representará el modelo latente.
# - Se deja explícito qué se estima y qué se observa.
# - No se ejecuta inferencia todavía.
# ============================================================

mcmc_model_template <- list(
  data = list(
    D_obs_single = NULL,    # observadas con heaping
    group_index = age_group_index
  ),
  latent = list(
    D_corr_single = NULL,   # distribución corregida
    theta_q = NULL          # proporciones latentes por quinquenio
  ),
  parameters = list(
    h_intensity = NA_real_, # intensidad estimada de heaping
    smoothing_param = NA_real_
  ),
  constraints = list(
    conserve_quinquenio_totals = TRUE,
    smooth_within_quinquenio = TRUE
  )
)

# CHECK estructural
stopifnot(
  all(c("data","latent","parameters","constraints") %in% names(mcmc_model_template)),
  mcmc_model_template$constraints$conserve_quinquenio_totals == TRUE
)

names(mcmc_model_template)

# ============================================================
# Parte 16 — Decisión: el MCMC estima h_intensity
# - Se marca explícitamente que h_intensity es parámetro a inferir.
# - Se valida que el template mantiene las restricciones clave.
# ============================================================

mcmc_model_template$parameters_to_infer <- c("h_intensity", "smoothing_param")

# CHECK: h_intensity debe estar incluido y la conservación por quinquenio debe mantenerse
stopifnot(
  "h_intensity" %in% mcmc_model_template$parameters_to_infer,
  mcmc_model_template$constraints$conserve_quinquenio_totals == TRUE
)

list(
  parameters_to_infer = mcmc_model_template$parameters_to_infer,
  conserve_quinquenio_totals = mcmc_model_template$constraints$conserve_quinquenio_totals
)


# ============================================================
# Parte 17 — Plantilla del ABI (GA): cromosoma y función objetivo
# - Se define el cromosoma: (w_id, lambda).
# - Se define la estructura de la función de pérdida L(w, lambda).
# - No se ejecuta GA todavía.
# ============================================================

abi_template <- list(
  decision_vars = list(
    w_id = list(type = "integer", min = 1, max = nrow(W)),
    lambda = list(type = "continuous", min = 0, max = 1)
  ),
  objective = list(
    name = "L",
    form = "lambda * instability(w) + (1-lambda) * error(w)",
    instability_metric = "sd_or_iqr_of_c_hat",
    error_metric = "abs_bias_or_rmse_vs_c_true"
  ),
  selection_rule = "argmin_L",
  notes = "El ABI opera sobre outputs del DDM, antes y después de MCMC, y selecciona una decisión operativa robusta."
)

# CHECK: estructura mínima y límites coherentes
stopifnot(
  abi_template$decision_vars$w_id$max == nrow(W),
  abi_template$decision_vars$lambda$min == 0,
  abi_template$decision_vars$lambda$max == 1
)

names(abi_template)


# ============================================================
# Parte 18 — Configuración del mini-piloto (solo planificación operativa)
# - Se fija el escenario, número de réplicas y salidas mínimas.
# - Se fijan checks esperados para pasar al experimento grande.
# ============================================================

pilot_config <- list(
  scenario_id = 1,             # S1_Control_ideal
  R = 50,                      # mini-piloto
  sexes = sex_levels,
  times = time_points,
  ddm_methods = ddm_methods,
  windows = W,
  heaping_level = "bajo",
  use_mcmc = FALSE,            # primer piloto: solo baseline DDM
  outputs_expected = c(
    "P_obs_q", "D_obs_q",
    "DDM_c_hat_by_window"
  ),
  checks = c(
    "agregacion_simple_a_quinquenal_consistente",
    "c_hat_en_rango_plausible",
    "dispersión_por_ventana_baja_en_control"
  )
)

# CHECK: consistencia mínima
stopifnot(
  pilot_config$scenario_id == 1,
  pilot_config$R > 0,
  pilot_config$use_mcmc == FALSE
)

pilot_config


# ============================================================
# Parte 19 — Réplica mínima (S1): defunciones a edad simple + heaping + agregación
# - Se construye un perfil suave de defunciones por edad simple.
# - Se aplica heaping de nivel bajo.
# - Se agrega a quinquenales usando age_group_index.
# - Se verifican conservación, dimensiones y no-negatividad.
# ============================================================

# 1) Fijar semilla de la réplica (trazabilidad)
seed_rep <- 1001
set.seed(seed_rep)

# 2) Seleccionar escenario 1 y heaping bajo
h_intensity <- param_map$heaping$bajo$h_intensity

# 3) Generar una forma suave de mortalidad (solo para piloto)
#    Se usa una curva creciente con la edad (tipo Gompertz simplificado).
base_rate <- exp((age_single - 40) / 18)
base_rate <- base_rate / max(base_rate)

# 4) Generar D_true_single por sexo y tiempo (t1, t2)
#    Para control ideal se mantienen diferencias suaves entre t1 y t2.
make_D_true <- function(mult = 1) {
  lambda <- 50 * mult * base_rate + 2
  rpois(length(age_single), lambda = lambda)
}

D_true_single_t1_H <- make_D_true(mult = 1.00)
D_true_single_t2_H <- make_D_true(mult = 1.03)

D_true_single_t1_M <- make_D_true(mult = 0.90)
D_true_single_t2_M <- make_D_true(mult = 0.93)

# 5) Aplicar subregistro global (c_true = 0.9 en S1) sobre D_true_single
c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 1]
c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 1]

apply_underreporting_binom <- function(D, c_level) {
  rbinom(length(D), size = D, prob = c_level)
}

D_obs_single_t1_H <- apply_underreporting_binom(D_true_single_t1_H, c_H)
D_obs_single_t2_H <- apply_underreporting_binom(D_true_single_t2_H, c_H)

D_obs_single_t1_M <- apply_underreporting_binom(D_true_single_t1_M, c_M)
D_obs_single_t2_M <- apply_underreporting_binom(D_true_single_t2_M, c_M)

# 6) Aplicar heaping bajo (0 y 5) a las observadas
D_obs_single_t1_H_heap <- apply_heaping(D_obs_single_t1_H, h_intensity, age_single, is_heap_age)
D_obs_single_t2_H_heap <- apply_heaping(D_obs_single_t2_H, h_intensity, age_single, is_heap_age)

D_obs_single_t1_M_heap <- apply_heaping(D_obs_single_t1_M, h_intensity, age_single, is_heap_age)
D_obs_single_t2_M_heap <- apply_heaping(D_obs_single_t2_M, h_intensity, age_single, is_heap_age)

# 7) Agregar a quinquenales: suma por grupo
aggregate_to_quinquenal <- function(D_single) {
  as.numeric(tapply(D_single, age_group_index, sum))
}

D_obs_q_t1_H <- aggregate_to_quinquenal(D_obs_single_t1_H_heap)
D_obs_q_t2_H <- aggregate_to_quinquenal(D_obs_single_t2_H_heap)

D_obs_q_t1_M <- aggregate_to_quinquenal(D_obs_single_t1_M_heap)
D_obs_q_t2_M <- aggregate_to_quinquenal(D_obs_single_t2_M_heap)

# 8) CHECKS: conservación y dimensiones
stopifnot(
  length(D_obs_q_t1_H) == length(age_labels),
  abs(sum(D_obs_q_t1_H) - sum(D_obs_single_t1_H_heap)) < 1e-6,
  abs(sum(D_obs_q_t1_M) - sum(D_obs_single_t1_M_heap)) < 1e-6,
  all(D_obs_q_t1_H >= 0),
  all(D_obs_q_t1_M >= 0)
)

# 9) Confirmación resumida (solo lo mínimo)
list(
  seed = seed_rep,
  h_intensity = h_intensity,
  total_obs_single_t1 = c(H = sum(D_obs_single_t1_H_heap), M = sum(D_obs_single_t1_M_heap)),
  total_obs_q_t1 = c(H = sum(D_obs_q_t1_H), M = sum(D_obs_q_t1_M)),
  heap_share_t1_H = sum(D_obs_single_t1_H_heap[is_heap_age]) / sum(D_obs_single_t1_H_heap),
  heap_share_t1_M = sum(D_obs_single_t1_M_heap[is_heap_age]) / sum(D_obs_single_t1_M_heap)
)


# ============================================================
# Parte 20 — Empaquetado de una réplica en el formato estándar
# - Se crea un objeto rep1 siguiendo replicate_record_template.
# - Se almacenan defunciones observadas en edad simple y quinquenal.
# - Se validan campos y dimensiones [edad, sexo, tiempo].
# ============================================================

# 1) Crear réplica basada en el template
rep1 <- replicate_record_template

# 2) Meta
rep1$meta$scenario_id <- 1L
rep1$meta$replicate_id <- 1L
rep1$meta$seed <- seed_rep

# 3) Truth: c_true por sexo (escenario 1)
rep1$truth$c_true <- c(H = c_H, M = c_M)

# 4) Guardar D_obs en edad simple (array [edad_simple, sexo, tiempo])
rep1$fine_age$D_obs_single <- array(
  data = NA_real_,
  dim = c(length(age_single), length(sex_levels), length(time_points)),
  dimnames = list(age = age_single, sex = sex_levels, time = time_points)
)

rep1$fine_age$D_obs_single[, "H", "t1"] <- D_obs_single_t1_H_heap
rep1$fine_age$D_obs_single[, "H", "t2"] <- D_obs_single_t2_H_heap
rep1$fine_age$D_obs_single[, "M", "t1"] <- D_obs_single_t1_M_heap
rep1$fine_age$D_obs_single[, "M", "t2"] <- D_obs_single_t2_M_heap

# 5) Guardar D_obs en quinquenales (array [edad_q, sexo, tiempo])
rep1$arrays$D_obs_q <- array(
  data = NA_real_,
  dim = c(length(age_labels), length(sex_levels), length(time_points)),
  dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
)

rep1$arrays$D_obs_q[, "H", "t1"] <- D_obs_q_t1_H
rep1$arrays$D_obs_q[, "H", "t2"] <- D_obs_q_t2_H
rep1$arrays$D_obs_q[, "M", "t1"] <- D_obs_q_t1_M
rep1$arrays$D_obs_q[, "M", "t2"] <- D_obs_q_t2_M

# 6) CHECKS: campos y dimensiones
stopifnot(
  rep1$meta$scenario_id == 1L,
  rep1$meta$replicate_id == 1L,
  all(names(rep1$truth$c_true) == sex_levels),
  all(dim(rep1$fine_age$D_obs_single) == c(86, 2, 2)),
  all(dim(rep1$arrays$D_obs_q) == c(18, 2, 2)),
  abs(sum(rep1$fine_age$D_obs_single[, "H", "t1"]) - sum(rep1$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
  abs(sum(rep1$fine_age$D_obs_single[, "M", "t1"]) - sum(rep1$arrays$D_obs_q[, "M", "t1"])) < 1e-6
)

# 7) Confirmación mínima
list(
  meta = rep1$meta,
  c_true = rep1$truth$c_true,
  totals_t1 = c(
    H = sum(rep1$arrays$D_obs_q[, "H", "t1"]),
    M = sum(rep1$arrays$D_obs_q[, "M", "t1"])
  )
)


# ============================================================
# Parte 21 — Función simulate_one_rep() para el escenario 1 (piloto)
# - Se encapsula la generación de una réplica completa (S1).
# - Se mantiene trazabilidad por semilla.
# - Se incluyen checks internos mínimos.
# ============================================================

simulate_one_rep <- function(scenario_id, replicate_id, seed) {
  
  # Se fija semilla para reproducibilidad de la réplica
  set.seed(seed)
  
  # Se inicializa record con el template estándar
  rep <- replicate_record_template
  rep$meta$scenario_id <- as.integer(scenario_id)
  rep$meta$replicate_id <- as.integer(replicate_id)
  rep$meta$seed <- as.integer(seed)
  
  # Solo se implementa S1 en el piloto; otros escenarios se agregan después
  if (scenario_id != 1) {
    stop("En el piloto actual, simulate_one_rep() solo implementa scenario_id = 1.")
  }
  
  # Parámetros del escenario 1
  h_intensity <- param_map$heaping$bajo$h_intensity
  c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 1]
  c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 1]
  
  # Mortalidad suave (perfil base)
  base_rate <- exp((age_single - 40) / 18)
  base_rate <- base_rate / max(base_rate)
  
  make_D_true <- function(mult = 1) {
    lambda <- 50 * mult * base_rate + 2
    rpois(length(age_single), lambda = lambda)
  }
  
  apply_underreporting_binom <- function(D, c_level) {
    rbinom(length(D), size = D, prob = c_level)
  }
  
  aggregate_to_quinquenal <- function(D_single) {
    as.numeric(tapply(D_single, age_group_index, sum))
  }
  
  # Generar D_true (edad simple)
  D_true_t1_H <- make_D_true(mult = 1.00)
  D_true_t2_H <- make_D_true(mult = 1.03)
  D_true_t1_M <- make_D_true(mult = 0.90)
  D_true_t2_M <- make_D_true(mult = 0.93)
  
  # Subregistro global
  D_obs_t1_H <- apply_underreporting_binom(D_true_t1_H, c_H)
  D_obs_t2_H <- apply_underreporting_binom(D_true_t2_H, c_H)
  D_obs_t1_M <- apply_underreporting_binom(D_true_t1_M, c_M)
  D_obs_t2_M <- apply_underreporting_binom(D_true_t2_M, c_M)
  
  # Heaping bajo
  D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
  D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
  D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
  D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
  
  # Guardar edad simple
  rep$fine_age$D_obs_single <- array(
    data = NA_real_,
    dim = c(length(age_single), length(sex_levels), length(time_points)),
    dimnames = list(age = age_single, sex = sex_levels, time = time_points)
  )
  rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
  rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
  rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
  rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
  
  # Guardar quinquenales
  rep$arrays$D_obs_q <- array(
    data = NA_real_,
    dim = c(length(age_labels), length(sex_levels), length(time_points)),
    dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
  )
  rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
  rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
  rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
  rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
  
  # Truth
  rep$truth$c_true <- c(H = c_H, M = c_M)
  
  # CHECK: conservación simple→quinquenal (t1)
  stopifnot(
    abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
    abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6
  )
  
  rep
}

# CHECK externo: ejecutar una réplica y verificar campos clave
rep_test <- simulate_one_rep(scenario_id = 1, replicate_id = 2, seed = 1002)

stopifnot(
  rep_test$meta$scenario_id == 1L,
  rep_test$meta$replicate_id == 2L,
  all(dim(rep_test$arrays$D_obs_q) == c(18, 2, 2))
)

list(
  meta = rep_test$meta,
  totals_t1 = c(
    H = sum(rep_test$arrays$D_obs_q[, "H", "t1"]),
    M = sum(rep_test$arrays$D_obs_q[, "M", "t1"])
  )
)


# ============================================================
# Parte 22 — Mini-piloto: correr R=50 réplicas del escenario 1
# - Se simulan 50 réplicas usando simulate_one_rep().
# - Se calcula un resumen mínimo de totales y heap_share por sexo.
# - Se valida que no existan valores faltantes y que los rangos sean plausibles.
# ============================================================

R_pilot <- pilot_config$R

# 1) Ejecutar réplicas
pilot_reps <- vector("list", R_pilot)

for (r in 1:R_pilot) {
  pilot_reps[[r]] <- simulate_one_rep(
    scenario_id = pilot_config$scenario_id,
    replicate_id = r,
    seed = 2000 + r
  )
}

# 2) Resumen mínimo por réplica (t1)
pilot_summary <- data.frame(
  replicate_id = 1:R_pilot,
  total_H_t1 = NA_real_,
  total_M_t1 = NA_real_,
  heap_share_H_t1 = NA_real_,
  heap_share_M_t1 = NA_real_
)

for (r in 1:R_pilot) {
  rep <- pilot_reps[[r]]
  
  D_H_t1 <- rep$fine_age$D_obs_single[, "H", "t1"]
  D_M_t1 <- rep$fine_age$D_obs_single[, "M", "t1"]
  
  pilot_summary$total_H_t1[r] <- sum(rep$arrays$D_obs_q[, "H", "t1"])
  pilot_summary$total_M_t1[r] <- sum(rep$arrays$D_obs_q[, "M", "t1"])
  pilot_summary$heap_share_H_t1[r] <- sum(D_H_t1[is_heap_age]) / sum(D_H_t1)
  pilot_summary$heap_share_M_t1[r] <- sum(D_M_t1[is_heap_age]) / sum(D_M_t1)
}

# 3) CHECKS agregados
stopifnot(
  nrow(pilot_summary) == R_pilot,
  all(is.finite(pilot_summary$total_H_t1)),
  all(is.finite(pilot_summary$total_M_t1)),
  all(pilot_summary$total_H_t1 > 0),
  all(pilot_summary$total_M_t1 > 0),
  all(pilot_summary$heap_share_H_t1 > 0),
  all(pilot_summary$heap_share_M_t1 > 0)
)

# 4) Confirmación resumida (estadísticos simples)
list(
  totals_H_t1 = summary(pilot_summary$total_H_t1),
  totals_M_t1 = summary(pilot_summary$total_M_t1),
  heap_share_H_t1 = summary(pilot_summary$heap_share_H_t1),
  heap_share_M_t1 = summary(pilot_summary$heap_share_M_t1)
)


# ============================================================
# Parte 23 — DDM baseline (stub): estructura de salida + checks
# - Se define una función ddm_baseline_stub() que produce la estructura esperada.
# - No calcula c_hat real todavía (pone NA).
# - Se valida que el output tenga todas las combinaciones (sexo × método × ventana).
# ============================================================

ddm_baseline_stub <- function(rep, W, ddm_methods) {
  
  # Se extrae metadata mínima
  scenario_id <- rep$meta$scenario_id
  replicate_id <- rep$meta$replicate_id
  
  # Se arma grilla de resultados esperados
  grid <- expand.grid(
    scenario_id = scenario_id,
    replicate_id = replicate_id,
    sex = sex_levels,
    method = ddm_methods,
    w_id = W$w_id,
    stringsAsFactors = FALSE
  )
  
  # Se agrega información de ventana
  grid$a_min <- W$a_min[match(grid$w_id, W$w_id)]
  grid$a_max <- W$a_max[match(grid$w_id, W$w_id)]
  
  # c_hat aún no se calcula (stub)
  grid$c_hat <- NA_real_
  
  # CHECK: número de filas esperado
  expected_n <- length(sex_levels) * length(ddm_methods) * nrow(W)
  stopifnot(nrow(grid) == expected_n)
  
  grid
}

# CHECK externo: ejecutar stub para una réplica y verificar tamaño
ddm_stub_out <- ddm_baseline_stub(rep_test, W, ddm_methods)

stopifnot(
  nrow(ddm_stub_out) == length(sex_levels) * length(ddm_methods) * nrow(W),
  all(c("scenario_id","replicate_id","sex","method","w_id","a_min","a_max","c_hat") %in% names(ddm_stub_out))
)

head(ddm_stub_out, 6)


# ============================================================
# Parte 24 — Extensión S1: generar población quinquenal P_obs_q
# - Se agrega P_obs_q al contrato de réplica.
# - Se usa un perfil suave y estable entre t1 y t2 (control ideal).
# - Se validan dimensiones y positividad.
# ============================================================

# 1) Función auxiliar: perfil poblacional suave (más masa en edades jóvenes)
make_P_q <- function(mult = 1) {
  # Perfil decreciente con edad (simple, interpretable para piloto)
  age_q_mid <- seq(2.5, 87.5, by = 5)
  shape <- exp(-age_q_mid / 35)
  shape <- shape / sum(shape)
  
  N <- round(50000 * mult)   # tamaño total de población (piloto)
  P <- as.numeric(rmultinom(1, size = N, prob = shape))
  P
}

# 2) Generar P_obs_q para rep_test (S1) por sexo y tiempo
P_t1_H <- make_P_q(mult = 1.00)
P_t2_H <- make_P_q(mult = 1.01)

P_t1_M <- make_P_q(mult = 1.02)
P_t2_M <- make_P_q(mult = 1.03)

# 3) Inyectar en rep_test (en el piloto se puede usar un objeto nuevo)
rep_test$arrays$P_obs_q <- array(
  data = NA_real_,
  dim = c(length(age_labels), length(sex_levels), length(time_points)),
  dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
)

rep_test$arrays$P_obs_q[, "H", "t1"] <- P_t1_H
rep_test$arrays$P_obs_q[, "H", "t2"] <- P_t2_H
rep_test$arrays$P_obs_q[, "M", "t1"] <- P_t1_M
rep_test$arrays$P_obs_q[, "M", "t2"] <- P_t2_M

# 4) CHECK: dimensiones y positividad
stopifnot(
  all(dim(rep_test$arrays$P_obs_q) == c(18,2,2)),
  all(rep_test$arrays$P_obs_q >= 0),
  sum(rep_test$arrays$P_obs_q[, "H", "t1"]) > 0,
  sum(rep_test$arrays$P_obs_q[, "M", "t1"]) > 0
)

# 5) Confirmación mínima
list(
  P_totals_t1 = c(
    H = sum(rep_test$arrays$P_obs_q[, "H", "t1"]),
    M = sum(rep_test$arrays$P_obs_q[, "M", "t1"])
  ),
  P_totals_t2 = c(
    H = sum(rep_test$arrays$P_obs_q[, "H", "t2"]),
    M = sum(rep_test$arrays$P_obs_q[, "M", "t2"])
  )
)


# ============================================================
# Parte 24b — Parche: añadir P_obs_q a todas las réplicas del piloto ya simuladas
# - Se genera P_obs_q por réplica con un perfil suave.
# - Se valida dimensiones en la primera y última réplica.
# ============================================================

make_P_q <- function(mult = 1) {
  age_q_mid <- seq(2.5, 87.5, by = 5)
  shape <- exp(-age_q_mid / 35)
  shape <- shape / sum(shape)
  
  N <- round(50000 * mult)
  as.numeric(rmultinom(1, size = N, prob = shape))
}

for (r in 1:length(pilot_reps)) {
  set.seed(9000 + r)
  
  P_t1_H <- make_P_q(mult = 1.00)
  P_t2_H <- make_P_q(mult = 1.01)
  P_t1_M <- make_P_q(mult = 1.02)
  P_t2_M <- make_P_q(mult = 1.03)
  
  pilot_reps[[r]]$arrays$P_obs_q <- array(
    data = NA_real_,
    dim = c(length(age_labels), length(sex_levels), length(time_points)),
    dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
  )
  
  pilot_reps[[r]]$arrays$P_obs_q[, "H", "t1"] <- P_t1_H
  pilot_reps[[r]]$arrays$P_obs_q[, "H", "t2"] <- P_t2_H
  pilot_reps[[r]]$arrays$P_obs_q[, "M", "t1"] <- P_t1_M
  pilot_reps[[r]]$arrays$P_obs_q[, "M", "t2"] <- P_t2_M
}

stopifnot(
  all(dim(pilot_reps[[1]]$arrays$P_obs_q) == c(18,2,2)),
  all(dim(pilot_reps[[length(pilot_reps)]]$arrays$P_obs_q) == c(18,2,2))
)

print("P_obs_q añadido a pilot_reps: OK")




# ============================================================
# Parte 25 — Pre-cálculos DDM (insumos por sexo y ventana)
# - Se construye una tabla por ventana con P(t1), P(t2), D(t1), D(t2) agregadas.
# - Se calcula una tasa de crecimiento simple r = log(P2/P1) por ventana.
# - Se valida que no existan divisiones por cero.
# ============================================================

build_ddm_inputs <- function(rep, W) {
  
  out <- expand.grid(
    sex = sex_levels,
    w_id = W$w_id,
    stringsAsFactors = FALSE
  )
  out$a_min <- W$a_min[match(out$w_id, W$w_id)]
  out$a_max <- W$a_max[match(out$w_id, W$w_id)]
  
  # Función auxiliar: obtener índices de edad_q dentro de ventana
  get_ageq_idx <- function(a_min, a_max) {
    mid <- seq(2.5, 87.5, by = 5)
    which(mid >= a_min & mid <= a_max)
  }
  
  out$P1 <- NA_real_
  out$P2 <- NA_real_
  out$D1 <- NA_real_
  out$D2 <- NA_real_
  out$r_window <- NA_real_
  
  for (i in seq_len(nrow(out))) {
    sx <- out$sex[i]
    idx <- get_ageq_idx(out$a_min[i], out$a_max[i])
    
    P1 <- sum(rep$arrays$P_obs_q[idx, sx, "t1"])
    P2 <- sum(rep$arrays$P_obs_q[idx, sx, "t2"])
    D1 <- sum(rep$arrays$D_obs_q[idx, sx, "t1"])
    D2 <- sum(rep$arrays$D_obs_q[idx, sx, "t2"])
    
    out$P1[i] <- P1
    out$P2[i] <- P2
    out$D1[i] <- D1
    out$D2[i] <- D2
    out$r_window[i] <- log(P2 / P1)
  }
  
  # CHECKS: P1 y P2 deben ser >0 para calcular log
  stopifnot(
    all(out$P1 > 0),
    all(out$P2 > 0),
    all(is.finite(out$r_window))
  )
  
  out
}

ddm_inputs_test <- build_ddm_inputs(rep_test, W)

# Confirmación mínima
head(ddm_inputs_test, 6)


# ============================================================
# Parte 26 — Estimador provisional (proxy) de completitud por ventana
# - Se calcula c_hat_proxy por sexo y ventana usando ddm_inputs.
# - Se calibra una constante K en el escenario control para centrar en ~0.9.
# - Se valida que 0 < c_hat <= 1.
# ============================================================

compute_c_hat_proxy <- function(ddm_inputs, target_center = 0.90) {
  
  # 1) Score base por ventana: tasa cruda de defunciones sobre población (promedio)
  score <- (ddm_inputs$D1 + ddm_inputs$D2) / (ddm_inputs$P1 + ddm_inputs$P2)
  
  # 2) Calibración simple: K para que la mediana global quede cerca del target
  K <- target_center / median(score, na.rm = TRUE)
  
  # 3) c_hat provisional (clipeado a (0,1])
  c_hat <- score * K
  c_hat <- pmax(1e-6, pmin(1, c_hat))
  
  out <- ddm_inputs
  out$c_hat_proxy <- c_hat
  out$K_used <- K
  
  # CHECK: rango válido
  stopifnot(
    all(out$c_hat_proxy > 0),
    all(out$c_hat_proxy <= 1),
    is.finite(out$K_used[1])
  )
  
  out
}

ddm_proxy_test <- compute_c_hat_proxy(ddm_inputs_test, target_center = 0.90)

# Confirmación mínima
summary(ddm_proxy_test$c_hat_proxy)


# ============================================================
# Parte 27 — DDM baseline (proxy): tabla completa c_hat por sexo × método × ventana
# - Se construyen insumos DDM desde la réplica.
# - Se calcula c_hat_proxy.
# - Se devuelve estructura estándar con c_hat (ya no NA).
# ============================================================

ddm_baseline_proxy <- function(rep, W, ddm_methods, target_center = 0.90) {
  
  # 1) Construir insumos por sexo y ventana
  ddm_inputs <- build_ddm_inputs(rep, W)
  
  # 2) Calcular proxy de completitud
  ddm_proxy <- compute_c_hat_proxy(ddm_inputs, target_center = target_center)
  
  # 3) Expandir por método (por ahora mismo proxy para GGB y SEG)
  out <- expand.grid(
    scenario_id = rep$meta$scenario_id,
    replicate_id = rep$meta$replicate_id,
    sex = sex_levels,
    method = ddm_methods,
    w_id = W$w_id,
    stringsAsFactors = FALSE
  )
  
  out$a_min <- W$a_min[match(out$w_id, W$w_id)]
  out$a_max <- W$a_max[match(out$w_id, W$w_id)]
  
  # 4) Mapear c_hat_proxy (depende solo de sexo y ventana)
  key <- paste(ddm_proxy$sex, ddm_proxy$w_id)
  c_map <- setNames(ddm_proxy$c_hat_proxy, key)
  
  out$c_hat <- c_map[paste(out$sex, out$w_id)]
  
  # CHECKS
  stopifnot(
    all(is.finite(out$c_hat)),
    all(out$c_hat > 0),
    all(out$c_hat <= 1),
    nrow(out) == length(sex_levels) * length(ddm_methods) * nrow(W)
  )
  
  out
}

# CHECK externo: ejecutar para rep_test
ddm_out_test <- ddm_baseline_proxy(rep_test, W, ddm_methods, target_center = 0.90)

summary(ddm_out_test$c_hat)


# ============================================================
# Parte 28 — Métricas del mini-piloto (R=50) con DDM proxy
# - Se computa c_hat por réplica usando ddm_baseline_proxy().
# - Se calcula RMSE vs c_true y estabilidad (IQR) por ventana.
# ============================================================

R_pilot <- pilot_config$R
scenario_id <- pilot_config$scenario_id

# 1) Calcular c_hat por réplica (lista de data.frames)
ddm_results_list <- vector("list", R_pilot)

for (r in 1:R_pilot) {
  rep <- pilot_reps[[r]]  # ya está simulado en Parte 22
  
  # Asegurar que la réplica tiene población (si no, se detiene con mensaje claro)
  if (is.null(rep$arrays$P_obs_q)) stop("Falta P_obs_q en pilot_reps. Asegurar Parte 24 dentro de la simulación.")
  
  ddm_results_list[[r]] <- ddm_baseline_proxy(rep, W, ddm_methods, target_center = 0.90)
}

ddm_results <- do.call(rbind, ddm_results_list)

# 2) Unir c_true por sexo para el escenario (S1)
c_true_H <- c_true_table$c_true_H[c_true_table$scenario_id == scenario_id]
c_true_M <- c_true_table$c_true_M[c_true_table$scenario_id == scenario_id]

ddm_results$c_true <- ifelse(ddm_results$sex == "H", c_true_H, c_true_M)

# 3) RMSE por sexo × método (agregado sobre réplicas y ventanas)
rmse <- function(x) sqrt(mean(x^2))

rmse_table <- ddm_results |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method) |>
  dplyr::summarise(
    rmse = rmse(err),
    mean_c_hat = mean(c_hat),
    iqr_c_hat = IQR(c_hat),
    .groups = "drop"
  )

# 4) Estabilidad por ventana: IQR sobre réplicas (por sexo × método × ventana)
iqr_by_window <- ddm_results |>
  dplyr::group_by(sex, method, w_id, a_min, a_max) |>
  dplyr::summarise(
    iqr_over_reps = IQR(c_hat),
    median_over_reps = median(c_hat),
    .groups = "drop"
  )

# 5) CHECKS: no NA y rangos válidos
stopifnot(
  all(is.finite(ddm_results$c_hat)),
  all(ddm_results$c_hat > 0 & ddm_results$c_hat <= 1),
  nrow(rmse_table) == length(sex_levels) * length(ddm_methods),
  all(is.finite(rmse_table$rmse)),
  all(is.finite(iqr_by_window$iqr_over_reps))
)

# 6) Confirmación mínima
list(
  rmse_table = rmse_table,
  iqr_by_window_head = head(iqr_by_window, 6)
)

# ============================================================
# Parte 29 ########### — Función objetivo ABI (IQR + RMSE por ventana)
# - Se construye L(w, lambda) usando métricas del piloto.
# - Se valida que produzca valores finitos.
# ============================================================

# 1) Preparar tabla por ventana con métricas agregadas
metrics_by_window <- ddm_results |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean(err^2)),
    iqr_w = IQR(c_hat),
    .groups = "drop"
  )

# 2) Función objetivo para un sexo y método dados
L_objective <- function(w_id, lambda, sex, method, metrics_table) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida.")
  
  L <- lambda * row$iqr_w + (1 - lambda) * row$rmse_w
  as.numeric(L)
}

# 3) Test de evaluación
L_test <- L_objective(
  w_id = 3,
  lambda = 0.5,
  sex = "H",
  method = "GGB",
  metrics_table = metrics_by_window
)

stopifnot(is.finite(L_test))

L_test
# ============================================================
# Parte 29 — Función objetivo ABI (IQR + RMSE por ventana)
# - Se construye L(w, lambda) usando métricas del piloto.
# - Se valida que produzca valores finitos.
# ============================================================

# 1) Preparar tabla por ventana con métricas agregadas
metrics_by_window <- ddm_results |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean(err^2)),
    iqr_w = IQR(c_hat),
    .groups = "drop"
  )

# 2) Función objetivo para un sexo y método dados
L_objective <- function(w_id, lambda, sex, method, metrics_table) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida.")
  
  L <- lambda * row$iqr_w + (1 - lambda) * row$rmse_w
  as.numeric(L)
}

# 3) Test de evaluación
L_test <- L_objective(
  w_id = 3,
  lambda = 0.5,
  sex = "H",
  method = "GGB",
  metrics_table = metrics_by_window
)

stopifnot(is.finite(L_test))

L_test



# ============================================================
# Parte 30 — ABI (GA): optimización de (w_id, lambda) para S1
# - Se minimiza L(w, lambda) = lambda*IQR_w + (1-lambda)*RMSE_w
# - Se optimiza por sexo y método.
# ============================================================

# 1) Función objetivo para GA (vector x = c(w_cont, lambda))
ga_obj <- function(x, sex, method, metrics_table) {
  
  w_cont <- x[1]
  lambda <- x[2]
  
  # Convertir w_cont a w_id entero válido
  w_id <- round(w_cont)
  w_id <- max(1, min(nrow(W), w_id))
  
  # Acotar lambda
  lambda <- max(0, min(1, lambda))
  
  # Calcular L
  L_objective(w_id = w_id, lambda = lambda, sex = sex, method = method, metrics_table = metrics_table)
}

# 2) Ejecutar GA por sexo×método
run_ga_for <- function(sex, method, metrics_table) {
  
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj(x, sex, method, metrics_table), # GA maximiza, por eso se pone negativo
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 30,
    maxiter = 60,
    run = 20,
    seed = 777
  )
}

ga_H_GGB <- run_ga_for("H", "GGB", metrics_by_window)
ga_H_SEG <- run_ga_for("H", "SEG", metrics_by_window)
ga_M_GGB <- run_ga_for("M", "GGB", metrics_by_window)
ga_M_SEG <- run_ga_for("M", "SEG", metrics_by_window)

# 3) Extraer soluciones
extract_solution <- function(ga_obj, sex, method) {
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  L_val <- L_objective(w_id, lambda, sex, method, metrics_by_window)
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val
  )
}

abi_solution <- rbind(
  extract_solution(ga_H_GGB, "H", "GGB"),
  extract_solution(ga_H_SEG, "H", "SEG"),
  extract_solution(ga_M_GGB, "M", "GGB"),
  extract_solution(ga_M_SEG, "M", "SEG")
)

# 4) CHECK: w_id y lambda en rango
stopifnot(
  all(abi_solution$w_id >= 1 & abi_solution$w_id <= nrow(W)),
  all(abi_solution$lambda >= 0 & abi_solution$lambda <= 1),
  all(is.finite(abi_solution$L))
)

abi_solution


# ============================================================
# Parte 31 — Decisión operativa: c_hat* por sexo (usando ventana ABI)
# - Se toma la ventana óptima por sexo.
# - Se calcula c_hat* como mediana sobre réplicas (robusto).
# ============================================================

# 1) Tomar solución ABI por sexo (elige GGB como referencia; SEG es igual en proxy)
abi_by_sex <- abi_solution |>
  dplyr::filter(method == "GGB") |>
  dplyr::select(sex, w_id, a_min, a_max, lambda)

# 2) Extraer c_hat por réplica para la ventana elegida (sexo H y M)
c_star <- abi_by_sex |>
  dplyr::rowwise() |>
  dplyr::mutate(
    c_hat_star_median = median(ddm_results$c_hat[
      ddm_results$sex == sex &
        ddm_results$method == "GGB" &
        ddm_results$w_id == w_id
    ]),
    c_hat_star_IQR = IQR(ddm_results$c_hat[
      ddm_results$sex == sex &
        ddm_results$method == "GGB" &
        ddm_results$w_id == w_id
    ]),
    c_true = ifelse(sex == "H", c_true_H, c_true_M),
    abs_bias = abs(c_hat_star_median - c_true)
  ) |>
  dplyr::ungroup()

# 3) CHECK: valores finitos y en rango
stopifnot(
  all(is.finite(c_star$c_hat_star_median)),
  all(c_star$c_hat_star_median > 0 & c_star$c_hat_star_median <= 1)
)

c_star


# ============================================================
# Parte 32 — Normalización de métricas antes de combinar en L
# ------------------------------------------------------------
# JUSTIFICACIÓN METODOLÓGICA:
# RMSE e IQR pueden tener escalas distintas.
# Si se combinan directamente, una métrica puede dominar la otra,
# forzando al GA hacia soluciones triviales (ej. IQR=0).
#
# Por ello, ambas métricas se normalizan a [0,1] usando:
#
#   metric_norm = metric / max(metric)
#
# De esta forma:
# - estabilidad y error quedan en la misma escala,
# - lambda refleja un verdadero trade-off,
# - se evita dominancia artificial.
# ============================================================

# 1) Calcular métricas base por ventana (ya existen en metrics_by_window)

metrics_norm <- metrics_by_window

metrics_norm$rmse_norm <- metrics_norm$rmse_w / max(metrics_norm$rmse_w)
metrics_norm$iqr_norm  <- metrics_norm$iqr_w  / max(metrics_norm$iqr_w)

# CHECK: ambas métricas deben quedar en [0,1]
stopifnot(
  all(metrics_norm$rmse_norm >= 0 & metrics_norm$rmse_norm <= 1),
  all(metrics_norm$iqr_norm  >= 0 & metrics_norm$iqr_norm  <= 1)
)

# 2) Nueva función objetivo normalizada
L_objective_norm <- function(w_id, lambda, sex, method, metrics_table) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida.")
  
  L <- lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm
  as.numeric(L)
}

# 3) Función GA actualizada (usa métrica normalizada)
ga_obj_norm <- function(x, sex, method, metrics_table) {
  
  w_cont <- x[1]
  lambda <- x[2]
  
  w_id <- round(w_cont)
  w_id <- max(1, min(nrow(W), w_id))
  lambda <- max(0, min(1, lambda))
  
  L_objective_norm(w_id, lambda, sex, method, metrics_table)
}

run_ga_norm <- function(sex, method, metrics_table) {
  
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_norm(x, sex, method, metrics_table),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 888
  )
}

# 4) Ejecutar nuevo GA normalizado
ga_H_GGB_n <- run_ga_norm("H", "GGB", metrics_norm)
ga_H_SEG_n <- run_ga_norm("H", "SEG", metrics_norm)
ga_M_GGB_n <- run_ga_norm("M", "GGB", metrics_norm)
ga_M_SEG_n <- run_ga_norm("M", "SEG", metrics_norm)

extract_solution_norm <- function(ga_obj, sex, method) {
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  L_val <- L_objective_norm(w_id, lambda, sex, method, metrics_norm)
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val
  )
}

abi_solution_norm <- rbind(
  extract_solution_norm(ga_H_GGB_n, "H", "GGB"),
  extract_solution_norm(ga_H_SEG_n, "H", "SEG"),
  extract_solution_norm(ga_M_GGB_n, "M", "GGB"),
  extract_solution_norm(ga_M_SEG_n, "M", "SEG")
)

# CHECK final
stopifnot(
  all(abi_solution_norm$w_id >= 1 & abi_solution_norm$w_id <= nrow(W)),
  all(abi_solution_norm$lambda >= 0 & abi_solution_norm$lambda <= 1),
  all(is.finite(abi_solution_norm$L))
)

abi_solution_norm

# ============================================================
# Parte 34a — Config mini-piloto para escenario 4
# ============================================================

pilot4_config <- list(
  scenario_id = 4,
  R = 50,
  sexes = sex_levels,
  times = time_points,
  ddm_methods = ddm_methods,
  windows = W,
  outputs_expected = c("P_obs_q", "D_obs_q", "DDM_c_hat_by_window"),
  checks = c(
    "agregacion_simple_a_quinquenal_consistente",
    "c_hat_en_rango_plausible",
    "variabilidad_ventanas_no_trivial"
  )
)

stopifnot(pilot4_config$scenario_id == 4, pilot4_config$R == 50)

pilot4_config


# ============================================================
# Parte 35 — simulate_one_rep() extendida: soporta escenarios 1 y 4
# - S1: control ideal (ya validado).
# - S4: peor caso (mig alta + heaping alto + subregistro U-shape por edad y sexo).
# - Se incluye P_obs_q dentro de la réplica (evita parches posteriores).
# ============================================================

simulate_one_rep <- function(scenario_id, replicate_id, seed) {
  
  set.seed(seed)
  
  rep <- replicate_record_template
  rep$meta$scenario_id <- as.integer(scenario_id)
  rep$meta$replicate_id <- as.integer(replicate_id)
  rep$meta$seed <- as.integer(seed)
  
  # ----------------------------------------------------------
  # Auxiliares comunes
  # ----------------------------------------------------------
  aggregate_to_quinquenal <- function(D_single) {
    as.numeric(tapply(D_single, age_group_index, sum))
  }
  
  make_P_q <- function(mult = 1) {
    age_q_mid <- seq(2.5, 87.5, by = 5)
    shape <- exp(-age_q_mid / 35)
    shape <- shape / sum(shape)
    N <- round(50000 * mult)
    as.numeric(rmultinom(1, size = N, prob = shape))
  }
  
  # ----------------------------------------------------------
  # Escenario 1 (S1): control ideal
  # ----------------------------------------------------------
  if (scenario_id == 1) {
    
    h_intensity <- param_map$heaping$bajo$h_intensity
    c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 1]
    c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 1]
    
    base_rate <- exp((age_single - 40) / 18)
    base_rate <- base_rate / max(base_rate)
    
    make_D_true <- function(mult = 1) {
      lambda <- 50 * mult * base_rate + 2
      rpois(length(age_single), lambda = lambda)
    }
    
    apply_underreporting_binom <- function(D, c_level) {
      rbinom(length(D), size = D, prob = c_level)
    }
    
    D_true_t1_H <- make_D_true(mult = 1.00)
    D_true_t2_H <- make_D_true(mult = 1.03)
    D_true_t1_M <- make_D_true(mult = 0.90)
    D_true_t2_M <- make_D_true(mult = 0.93)
    
    D_obs_t1_H <- apply_underreporting_binom(D_true_t1_H, c_H)
    D_obs_t2_H <- apply_underreporting_binom(D_true_t2_H, c_H)
    D_obs_t1_M <- apply_underreporting_binom(D_true_t1_M, c_M)
    D_obs_t2_M <- apply_underreporting_binom(D_true_t2_M, c_M)
    
    D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
    D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
    D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
    D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
    
    # Guardar edad simple
    rep$fine_age$D_obs_single <- array(
      data = NA_real_,
      dim = c(length(age_single), length(sex_levels), length(time_points)),
      dimnames = list(age = age_single, sex = sex_levels, time = time_points)
    )
    rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
    rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
    rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
    rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
    
    # Guardar quinquenales
    rep$arrays$D_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
    rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
    rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
    rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
    
    # Población quinquenal (incluida para DDM)
    rep$arrays$P_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$P_obs_q[, "H", "t1"] <- make_P_q(mult = 1.00)
    rep$arrays$P_obs_q[, "H", "t2"] <- make_P_q(mult = 1.01)
    rep$arrays$P_obs_q[, "M", "t1"] <- make_P_q(mult = 1.02)
    rep$arrays$P_obs_q[, "M", "t2"] <- make_P_q(mult = 1.03)
    
    rep$truth$c_true <- c(H = c_H, M = c_M)
    
    stopifnot(
      abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
      abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6
    )
    
    return(rep)
  }
  
  # ----------------------------------------------------------
  # Escenario 4 (S4): peor caso
  # ----------------------------------------------------------
  if (scenario_id == 4) {
    
    # Parámetros del escenario
    h_intensity <- param_map$heaping$alto$h_intensity
    c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 4]  # 0.88
    c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 4]  # 0.92
    
    # Subregistro U-shape base (se usará como perfil por edad)
    u_base <- param_map$underreporting$u_shape$u_base
    u_amp  <- param_map$underreporting$u_shape$u_amp
    
    # Completeness por edad (antes de reescalar a c_true por sexo)
    c_u <- build_c_u_shape(u_base, u_amp, u_age_profile)
    c_u_H <- c_u[1:length(age_labels)]            # quinquenal length 18
    c_u_M <- c_u[(length(age_labels)+1):(2*length(age_labels))]
    
    # Reescalar para que el promedio sea coherente con c_true por sexo
    # (Evita que el U-shape "cambie" el nivel global del escenario)
    c_u_H <- c_u_H * (c_H / mean(c_u_H))
    c_u_M <- c_u_M * (c_M / mean(c_u_M))
    
    # Acotar a (0,1]
    c_u_H <- pmax(1e-6, pmin(1, c_u_H))
    c_u_M <- pmax(1e-6, pmin(1, c_u_M))
    
    # Generar población (migración alta: se refleja en el cambio P t1→t2)
    rep$arrays$P_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    
    # Base poblacional
    P1_H <- make_P_q(mult = 1.00)
    P1_M <- make_P_q(mult = 1.02)
    
    # Migración alta (perfil m_age_profile ya está en [0,1] y favorece niñez+youth)
    # Se aplica como "shock" neto proporcional al tamaño total.
    m_amp <- param_map$migration$alta$m_amp
    mig_H <- round(m_amp["H"] * 50000 * m_age_profile)
    mig_M <- round(m_amp["M"] * 51000 * m_age_profile)
    
    P2_H <- pmax(0, P1_H + mig_H)
    P2_M <- pmax(0, P1_M + mig_M)
    
    rep$arrays$P_obs_q[, "H", "t1"] <- P1_H
    rep$arrays$P_obs_q[, "H", "t2"] <- P2_H
    rep$arrays$P_obs_q[, "M", "t1"] <- P1_M
    rep$arrays$P_obs_q[, "M", "t2"] <- P2_M
    
    # Generar defunciones "verdaderas" a edad simple (más dispersas que S1)
    base_rate <- exp((age_single - 38) / 16)
    base_rate <- base_rate / max(base_rate)
    
    make_D_true <- function(mult = 1) {
      lambda <- 55 * mult * base_rate + 3
      rpois(length(age_single), lambda = lambda)
    }
    
    D_true_t1_H <- make_D_true(mult = 1.05)
    D_true_t2_H <- make_D_true(mult = 1.08)
    D_true_t1_M <- make_D_true(mult = 0.95)
    D_true_t2_M <- make_D_true(mult = 0.98)
    
    # Subregistro diferencial por edad (U-shape) aplicado en quinquenales:
    # 1) Agregar D_true a quinquenales, 2) aplicar binomial por grupo con c_u_*, 3) desagregar con proporciones originales.
    # Esto mantiene coherencia con quinquenales y permite MCMC fino después.
    
    # Agregar D_true a quinquenales
    D_true_q_t1_H <- aggregate_to_quinquenal(D_true_t1_H)
    D_true_q_t2_H <- aggregate_to_quinquenal(D_true_t2_H)
    D_true_q_t1_M <- aggregate_to_quinquenal(D_true_t1_M)
    D_true_q_t2_M <- aggregate_to_quinquenal(D_true_t2_M)
    
    # Aplicar subregistro por grupo (binomial) usando c_u_H / c_u_M
    D_obs_q_t1_H <- rbinom(length(D_true_q_t1_H), size = D_true_q_t1_H, prob = c_u_H)
    D_obs_q_t2_H <- rbinom(length(D_true_q_t2_H), size = D_true_q_t2_H, prob = c_u_H)
    
    D_obs_q_t1_M <- rbinom(length(D_true_q_t1_M), size = D_true_q_t1_M, prob = c_u_M)
    D_obs_q_t2_M <- rbinom(length(D_true_q_t2_M), size = D_true_q_t2_M, prob = c_u_M)
    
    # Desagregar a edad simple respetando composición de D_true dentro de cada quinquenio
    # (Si en un quinquenio no hay masa, se reparte uniforme por seguridad)
    disaggregate_q_to_single <- function(D_single_true, D_q_obs) {
      out <- rep(0, length(D_single_true))
      
      for (g in 1:length(age_labels)) {
        idx <- which(age_group_index == g)
        mass <- sum(D_single_true[idx])
        
        if (mass > 0) {
          prop <- D_single_true[idx] / mass
        } else {
          prop <- rep(1/length(idx), length(idx))
        }
        
        out[idx] <- as.numeric(rmultinom(1, size = D_q_obs[g], prob = prop))
      }
      out
    }
    
    D_obs_t1_H <- disaggregate_q_to_single(D_true_t1_H, D_obs_q_t1_H)
    D_obs_t2_H <- disaggregate_q_to_single(D_true_t2_H, D_obs_q_t2_H)
    D_obs_t1_M <- disaggregate_q_to_single(D_true_t1_M, D_obs_q_t1_M)
    D_obs_t2_M <- disaggregate_q_to_single(D_true_t2_M, D_obs_q_t2_M)
    
    # Heaping alto aplicado a edad simple observada
    D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
    D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
    D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
    D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
    
    # Guardar edad simple
    rep$fine_age$D_obs_single <- array(
      data = NA_real_,
      dim = c(length(age_single), length(sex_levels), length(time_points)),
      dimnames = list(age = age_single, sex = sex_levels, time = time_points)
    )
    rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
    rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
    rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
    rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
    
    # Guardar quinquenales observadas (re-agregadas desde edad simple)
    rep$arrays$D_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
    rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
    rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
    rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
    
    rep$truth$c_true <- c(H = c_H, M = c_M)
    
    # CHECKS: conservación simple→quinquenal (t1)
    stopifnot(
      abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
      abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6,
      all(rep$arrays$P_obs_q >= 0),
      all(rep$arrays$D_obs_q >= 0)
    )
    
    return(rep)
  }
  
  stop("simulate_one_rep(): scenario_id no implementado todavía.")
}

# CHECK externo: crear una réplica S4 y validar dimensiones mínimas
rep4_test <- simulate_one_rep(scenario_id = 4, replicate_id = 1, seed = 4001)

stopifnot(
  rep4_test$meta$scenario_id == 4L,
  all(dim(rep4_test$arrays$P_obs_q) == c(18,2,2)),
  all(dim(rep4_test$arrays$D_obs_q) == c(18,2,2)),
  all(dim(rep4_test$fine_age$D_obs_single) == c(86,2,2))
)

list(
  meta = rep4_test$meta,
  c_true = rep4_test$truth$c_true,
  totals_t1 = c(
    H = sum(rep4_test$arrays$D_obs_q[, "H", "t1"]),
    M = sum(rep4_test$arrays$D_obs_q[, "M", "t1"])
  ),
  heap_share_t1 = c(
    H = sum(rep4_test$fine_age$D_obs_single[, "H", "t1"][is_heap_age]) / sum(rep4_test$fine_age$D_obs_single[, "H", "t1"]),
    M = sum(rep4_test$fine_age$D_obs_single[, "M", "t1"][is_heap_age]) / sum(rep4_test$fine_age$D_obs_single[, "M", "t1"])
  )
)



# ============================================================
# Parte 36 — Mini-piloto escenario 4 (R=50): proxy DDM + métricas + ABI normalizado
# ============================================================

R4 <- pilot4_config$R

# 1) Simular réplicas S4
pilot4_reps <- vector("list", R4)
for (r in 1:R4) {
  pilot4_reps[[r]] <- simulate_one_rep(
    scenario_id = 4,
    replicate_id = r,
    seed = 4000 + r
  )
}

# 2) DDM proxy por réplica (tabla larga)
ddm4_list <- vector("list", R4)
for (r in 1:R4) {
  ddm4_list[[r]] <- ddm_baseline_proxy(pilot4_reps[[r]], W, ddm_methods, target_center = 0.90)
}
ddm_results_S4 <- do.call(rbind, ddm4_list)

# 3) Adjuntar c_true según sexo (escenario 4)
c4_H <- c_true_table$c_true_H[c_true_table$scenario_id == 4]
c4_M <- c_true_table$c_true_M[c_true_table$scenario_id == 4]
ddm_results_S4$c_true <- ifelse(ddm_results_S4$sex == "H", c4_H, c4_M)

# 4) Métricas por ventana (para ABI): RMSE e IQR por sexo×método×ventana
metrics4_by_window <- ddm_results_S4 |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean(err^2)),
    iqr_w = IQR(c_hat),
    median_c_hat = median(c_hat),
    .groups = "drop"
  )

# 5) Normalización (A) explícita: métricas a [0,1] para evitar dominancia de escala
metrics4_norm <- metrics4_by_window
metrics4_norm$rmse_norm <- metrics4_norm$rmse_w / max(metrics4_norm$rmse_w)
metrics4_norm$iqr_norm  <- metrics4_norm$iqr_w  / max(metrics4_norm$iqr_w)

stopifnot(
  all(metrics4_norm$rmse_norm >= 0 & metrics4_norm$rmse_norm <= 1),
  all(metrics4_norm$iqr_norm  >= 0 & metrics4_norm$iqr_norm  <= 1)
)

# 6) Función objetivo normalizada para S4
L_objective_norm_S4 <- function(w_id, lambda, sex, method, metrics_table) {
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida.")
  
  as.numeric(lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm)
}

ga_obj_norm_S4 <- function(x, sex, method, metrics_table) {
  w_id <- max(1, min(nrow(W), round(x[1])))
  lambda <- max(0, min(1, x[2]))
  L_objective_norm_S4(w_id, lambda, sex, method, metrics_table)
}

run_ga_norm_S4 <- function(sex, method, metrics_table) {
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_norm_S4(x, sex, method, metrics_table),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 944
  )
}

extract_solution_norm_S4 <- function(ga_obj, sex, method, metrics_table) {
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  L_val <- L_objective_norm_S4(w_id, lambda, sex, method, metrics_table)
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val
  )
}

ga4_H_GGB <- run_ga_norm_S4("H", "GGB", metrics4_norm)
ga4_H_SEG <- run_ga_norm_S4("H", "SEG", metrics4_norm)
ga4_M_GGB <- run_ga_norm_S4("M", "GGB", metrics4_norm)
ga4_M_SEG <- run_ga_norm_S4("M", "SEG", metrics4_norm)

abi_solution_S4_norm <- rbind(
  extract_solution_norm_S4(ga4_H_GGB, "H", "GGB", metrics4_norm),
  extract_solution_norm_S4(ga4_H_SEG, "H", "SEG", metrics4_norm),
  extract_solution_norm_S4(ga4_M_GGB, "M", "GGB", metrics4_norm),
  extract_solution_norm_S4(ga4_M_SEG, "M", "SEG", metrics4_norm)
)

# 7) CHECKS finales: variabilidad no trivial y solución válida
stopifnot(
  sd(ddm_results_S4$c_hat) > 0,
  all(abi_solution_S4_norm$w_id >= 1 & abi_solution_S4_norm$w_id <= nrow(W)),
  all(abi_solution_S4_norm$lambda >= 0 & abi_solution_S4_norm$lambda <= 1),
  all(is.finite(abi_solution_S4_norm$L))
)

list(
  rmse_overall = ddm_results_S4 |>
    dplyr::mutate(err = c_hat - c_true) |>
    dplyr::group_by(sex, method) |>
    dplyr::summarise(rmse = sqrt(mean(err^2)), mean_c_hat = mean(c_hat), IQR_c_hat = IQR(c_hat), .groups="drop"),
  iqr_by_window_head = head(metrics4_by_window, 6),
  abi_solution_S4_norm = abi_solution_S4_norm
)


# ============================================================
# Parte 37 — Decisión operativa S4: c_hat* por sexo usando ventana ABI (normalizado)
# - Se toma la ventana óptima por sexo (método GGB como referencia).
# - Se reporta c_hat* como mediana sobre réplicas + IQR, y sesgo absoluto vs c_true.
# ============================================================

abi4_by_sex <- abi_solution_S4_norm |>
  dplyr::filter(method == "GGB") |>
  dplyr::select(sex, w_id, a_min, a_max, lambda)

c_star_S4 <- abi4_by_sex |>
  dplyr::rowwise() |>
  dplyr::mutate(
    c_hat_star_median = median(ddm_results_S4$c_hat[
      ddm_results_S4$sex == sex &
        ddm_results_S4$method == "GGB" &
        ddm_results_S4$w_id == w_id
    ]),
    c_hat_star_IQR = IQR(ddm_results_S4$c_hat[
      ddm_results_S4$sex == sex &
        ddm_results_S4$method == "GGB" &
        ddm_results_S4$w_id == w_id
    ]),
    c_true = ifelse(sex == "H", c4_H, c4_M),
    abs_bias = abs(c_hat_star_median - c_true)
  ) |>
  dplyr::ungroup()

stopifnot(
  all(is.finite(c_star_S4$c_hat_star_median)),
  all(c_star_S4$c_hat_star_median > 0 & c_star_S4$c_hat_star_median <= 1)
)

c_star_S4


# ============================================================
# Parte 38 — Data para gráficos S1 vs S4
# ============================================================



# ============================================================
# Parte H1 — Preparar tabla de RMSE por ventana (S1 + S4)
# ============================================================

# S1
heat_S1 <- ddm_results |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean(err^2)),
    .groups = "drop"
  ) |>
  dplyr::mutate(scenario = "S1")

# S4
heat_S4 <- ddm_results_S4 |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean(err^2)),
    .groups = "drop"
  ) |>
  dplyr::mutate(scenario = "S4")

heat_df <- dplyr::bind_rows(heat_S1, heat_S4) |>
  dplyr::mutate(
    scenario = factor(scenario, levels = c("S1","S4")),
    sex = factor(sex, levels = c("H","M")),
    method = factor(method, levels = c("GGB","SEG"))
  )

stopifnot(all(c("scenario","sex","method","w_id","rmse_w") %in% names(heat_df)))

print("heat_df listo: OK")

# ============================================================
# Parte H2 — Heatmap RMSE por ventana
# ============================================================

p_heat <- ggplot2::ggplot(
  heat_df,
  ggplot2::aes(
    x = factor(w_id),
    y = sex,
    fill = rmse_w
  )
) +
  ggplot2::geom_tile(color = "white") +
  ggplot2::facet_grid(method ~ scenario) +
  ggplot2::scale_fill_gradient(
    low = "#FEE8C8",
    high = "#E34A33"
  ) +
  ggplot2::labs(
    title = "RMSE por ventana, sexo y escenario",
    x = "Ventana (w_id)",
    y = "Sexo",
    fill = "RMSE"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.justification = "center",
    legend.direction = "horizontal"
  )

print(p_heat)


# ============================================================
# Parte L1 — Preparación de datos para gráficos de líneas
# ============================================================

# 1) RMSE por ventana para cada escenario×sexo×método×ventana
rmse_by_window_S1 <- ddm_results |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(rmse_w = sqrt(mean(err^2)), .groups = "drop") |>
  dplyr::mutate(scenario = "S1")

rmse_by_window_S4 <- ddm_results_S4 |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(rmse_w = sqrt(mean(err^2)), .groups = "drop") |>
  dplyr::mutate(scenario = "S4")

rmse_by_window <- dplyr::bind_rows(rmse_by_window_S1, rmse_by_window_S4) |>
  dplyr::mutate(
    scenario = factor(scenario, levels = c("S1","S4")),
    sex = factor(sex, levels = c("H","M")),
    method = factor(method, levels = c("GGB","SEG"))
  )

stopifnot(all(c("scenario","sex","method","w_id","rmse_w") %in% names(rmse_by_window)))

# 2) Referencias por escenario×sexo×método: promedio y mínimo RMSE
rmse_refs <- rmse_by_window |>
  dplyr::group_by(scenario, sex, method) |>
  dplyr::summarise(
    rmse_mean = mean(rmse_w),
    rmse_min  = min(rmse_w),
    w_best_naive = w_id[which.min(rmse_w)][1],
    .groups = "drop"
  )

# 3) Ventana elegida por ABI (S1 y S4) — usando objetos ya calculados
abi_S1 <- abi_solution_norm |>
  dplyr::mutate(scenario = "S1") |>
  dplyr::select(scenario, sex, method, w_id, lambda)

abi_S4 <- abi_solution_S4_norm |>
  dplyr::mutate(scenario = "S4") |>
  dplyr::select(scenario, sex, method, w_id, lambda)

abi_all <- dplyr::bind_rows(abi_S1, abi_S4) |>
  dplyr::mutate(
    scenario = factor(scenario, levels = c("S1","S4")),
    sex = factor(sex, levels = c("H","M")),
    method = factor(method, levels = c("GGB","SEG"))
  )

# 4) RMSE en la ventana elegida por ABI (para poner punto exacto)
abi_points <- abi_all |>
  dplyr::left_join(rmse_by_window, by = c("scenario","sex","method","w_id")) |>
  dplyr::rename(rmse_abi = rmse_w)

stopifnot(all(is.finite(abi_points$rmse_abi)))

print("Datos de líneas listos: OK")




# ============================================================
# Parte L2 — Figura 1: RMSE(w) + punto ABI + RMSE promedio y mínimo
# ============================================================

p_rmse_lines <- ggplot2::ggplot(
  rmse_by_window,
  ggplot2::aes(x = w_id, y = rmse_w, group = sex, linetype = sex)
) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(size = 1.6, alpha = 0.7) +
  
  # Línea RMSE promedio por sexo (por panel method×scenario)
  ggplot2::geom_hline(
    data = rmse_refs,
    ggplot2::aes(yintercept = rmse_mean, linetype = sex),
    linewidth = 0.5,
    alpha = 0.7
  ) +
  
  # Línea RMSE mínimo por sexo (por panel method×scenario)
  ggplot2::geom_hline(
    data = rmse_refs,
    ggplot2::aes(yintercept = rmse_min, linetype = sex),
    linewidth = 0.5,
    alpha = 0.7
  ) +
  
  # Punto de selección ABI
  ggplot2::geom_point(
    data = abi_points,
    ggplot2::aes(x = w_id, y = rmse_abi),
    size = 3.2,
    shape = 21,
    fill = "#5D478B",
    color = "#6B8E23"
  ) +
  
  ggplot2::facet_grid(method ~ scenario) +
  ggplot2::scale_x_continuous(breaks = 1:12) +
  ggplot2::labs(
    title = "RMSE por ventana (baseline) con referencias y ventana seleccionada por ABI",
    x = "Ventana (w_id)",
    y = "RMSE",
    linetype = "Sexo"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.justification = "center",
    legend.direction = "horizontal"
  )

print(p_rmse_lines)


# ============================================================
# Parte L3 — Figura 2: ΔRMSE respecto a promedio y mínimo
# ============================================================

delta_df <- rmse_by_window |>
  dplyr::left_join(rmse_refs, by = c("scenario","sex","method")) |>
  dplyr::mutate(
    delta_vs_mean = rmse_mean - rmse_w,
    delta_vs_min  = rmse_min  - rmse_w
  ) |>
  tidyr::pivot_longer(
    cols = c(delta_vs_mean, delta_vs_min),
    names_to = "delta_type",
    values_to = "delta_value"
  ) |>
  dplyr::mutate(
    delta_type = dplyr::recode(
      delta_type,
      "delta_vs_mean" = "Δ vs promedio",
      "delta_vs_min"  = "Δ vs mínimo"
    )
  )

p_delta_lines <- ggplot2::ggplot(
  delta_df,
  ggplot2::aes(x = w_id, y = delta_value, group = sex, linetype = sex)
) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.6, alpha = 0.7) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(size = 1.6, alpha = 0.7) +
  
  # Punto ABI (mostrado en ambos deltas)
  ggplot2::geom_point(
    data = abi_points |>
      dplyr::left_join(rmse_refs, by = c("scenario","sex","method")) |>
      dplyr::mutate(
        delta_vs_mean = rmse_mean - rmse_abi,
        delta_vs_min  = rmse_min  - rmse_abi
      ) |>
      tidyr::pivot_longer(
        cols = c(delta_vs_mean, delta_vs_min),
        names_to = "delta_type",
        values_to = "delta_value"
      ) |>
      dplyr::mutate(
        delta_type = dplyr::recode(
          delta_type,
          "delta_vs_mean" = "Δ vs promedio",
          "delta_vs_min"  = "Δ vs mínimo"
        )
      ),
    ggplot2::aes(x = w_id, y = delta_value),
    size = 3.2,
    shape = 21,
    fill = "#8B1C62",
    color = "#2e8b57"
  ) +
  
  ggplot2::facet_grid(delta_type + method ~ scenario) +
  ggplot2::scale_x_continuous(breaks = 1:12) +
  ggplot2::labs(
    title = "ΔRMSE por ventana respecto a referencias (promedio y mínimo)",
    x = "Ventana (w_id)",
    y = "ΔRMSE (positivo = mejora)",
    linetype = "Sexo"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.justification = "center",
    legend.direction = "horizontal"
  )

print(p_delta_lines)


# ============================================================
# Estética común para las dos figuras
# ============================================================

sex_colors <- c("H" = "#548b54", "M" = "#7A378B")  # azul / rojo

base_theme <- ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.box = "vertical",
    legend.title = ggplot2::element_text(size = 10),
    legend.text  = ggplot2::element_text(size = 9)
  )

# ============================================================
# Figura 1 — RMSE(w) + RMSE_promedio + RMSE_mínimo + ABI
# ============================================================

# Curvas RMSE(w)
p_rmse_lines2 <- ggplot2::ggplot(
  rmse_by_window,
  ggplot2::aes(x = w_id, y = rmse_w, color = sex, group = sex)
) +
  ggplot2::geom_line(linewidth = 0.5) +
  ggplot2::geom_point(size = 2.0, alpha = 0.85) +
  
  # RMSE promedio (por sexo)
  ggplot2::geom_hline(
    data = rmse_refs,
    ggplot2::aes(yintercept = rmse_mean, color = sex),
    linewidth = 0.6,
    linetype = "dotted",
    alpha = 0.9
  ) +
  
  # RMSE mínimo (por sexo)
  ggplot2::geom_hline(
    data = rmse_refs,
    ggplot2::aes(yintercept = rmse_min, color = sex),
    linewidth = 0.8,
    linetype = "dotdash",
    alpha = 0.9
  ) +
  
  # Punto ABI
  ggplot2::geom_point(
    data = abi_points,
    ggplot2::aes(x = w_id, y = rmse_abi),
    inherit.aes = FALSE,
    size = 3.6,
    shape = 21,
    fill = "aquamarine4",
    color = "deeppink4",
    stroke = 0.6
  ) +
  
  ggplot2::facet_grid(method ~ scenario) +
  ggplot2::scale_x_continuous(breaks = 1:12) +
  ggplot2::scale_color_manual(values = sex_colors) +
  ggplot2::labs(
    title = "RMSE por ventana (baseline) con referencias y ventana seleccionada por ABI",
    x = "Ventana (w_id)",
    y = "RMSE",
    color = "Sexo"
  ) +
  base_theme +
  
  # Leyenda extra para las referencias (manual con annotate + guide no es trivial);
  # Se deja claro en caption.
  ggplot2::labs(
    caption = "Líneas: RMSE(w). Horizontales punteadas: RMSE promedio. Horizontales punto-guion: RMSE mínimo. Punto negro: ventana elegida por ABI."
  )

print(p_rmse_lines2)


# ============================================================
# Preparar deltas para Figura 2
# ============================================================

delta_df2 <- rmse_by_window |>
  dplyr::left_join(rmse_refs, by = c("scenario","sex","method")) |>
  dplyr::mutate(
    `Δ vs promedio` = rmse_mean - rmse_w,
    `Δ vs mínimo`   = rmse_min  - rmse_w
  ) |>
  tidyr::pivot_longer(
    cols = c(`Δ vs promedio`, `Δ vs mínimo`),
    names_to = "referencia",
    values_to = "delta_rmse"
  )

abi_delta_points <- abi_points |>
  dplyr::left_join(rmse_refs, by = c("scenario","sex","method")) |>
  dplyr::mutate(
    `Δ vs promedio` = rmse_mean - rmse_abi,
    `Δ vs mínimo`   = rmse_min  - rmse_abi
  ) |>
  tidyr::pivot_longer(
    cols = c(`Δ vs promedio`, `Δ vs mínimo`),
    names_to = "referencia",
    values_to = "delta_rmse"
  )

stopifnot(all(is.finite(delta_df2$delta_rmse)), all(is.finite(abi_delta_points$delta_rmse)))

# ============================================================
# Figura 2 — ΔRMSE vs referencias (promedio y mínimo)
# ============================================================

p_delta_lines2 <- ggplot2::ggplot(
  delta_df2,
  ggplot2::aes(x = w_id, y = delta_rmse, color = sex, linetype = referencia, group = interaction(sex, referencia))
) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.7, alpha = 0.7) +
  ggplot2::geom_line(linewidth = 0.5) +
  ggplot2::geom_point(size = 2.0, alpha = 0.85) +
  
  # Punto ABI (para ambas referencias)
  ggplot2::geom_point(
    data = abi_delta_points,
    ggplot2::aes(x = w_id, y = delta_rmse),
    inherit.aes = FALSE,
    size = 3.6,
    shape = 21,
    fill = "darkgreen",
    color = "brown",
    stroke = 0.6
  ) +
  
  ggplot2::facet_grid(method ~ scenario) +
  ggplot2::scale_x_continuous(breaks = 1:12) +
  ggplot2::scale_color_manual(values = sex_colors) +
  ggplot2::labs(
    title = "ΔRMSE por ventana respecto a referencias (promedio y mínimo)",
    x = "Ventana (w_id)",
    y = "ΔRMSE (positivo = mejora)",
    color = "Sexo",
    linetype = "Referencia"
  ) +
  base_theme +
  ggplot2::labs(
    caption = "ΔRMSE = RMSE(referencia) − RMSE(w). Punto negro: ventana elegida por ABI."
  )

print(p_delta_lines2)


#===================

simulate_one_rep <- function(scenario_id, replicate_id, seed) {
  
  set.seed(seed)
  
  rep <- replicate_record_template
  rep$meta$scenario_id  <- as.integer(scenario_id)
  rep$meta$replicate_id <- as.integer(replicate_id)
  rep$meta$seed         <- as.integer(seed)
  
  # ----------------------------------------------------------
  # Auxiliares comunes
  # ----------------------------------------------------------
  aggregate_to_quinquenal <- function(D_single) {
    as.numeric(tapply(D_single, age_group_index, sum))
  }
  
  make_P_q <- function(mult = 1) {
    age_q_mid <- seq(2.5, 87.5, by = 5)
    shape <- exp(-age_q_mid / 35)
    shape <- shape / sum(shape)
    N <- round(50000 * mult)
    as.numeric(rmultinom(1, size = N, prob = shape))
  }
  
  apply_underreporting_binom <- function(D, c_level) {
    rbinom(length(D), size = D, prob = c_level)
  }
  
  # ==========================================================
  # Escenario 1 (S1): control ideal
  # ==========================================================
  if (scenario_id == 1) {
    
    h_intensity <- param_map$heaping$bajo$h_intensity
    c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 1]
    c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 1]
    
    base_rate <- exp((age_single - 40) / 18)
    base_rate <- base_rate / max(base_rate)
    
    make_D_true <- function(mult = 1) {
      lambda <- 50 * mult * base_rate + 2
      rpois(length(age_single), lambda = lambda)
    }
    
    D_true_t1_H <- make_D_true(mult = 1.00)
    D_true_t2_H <- make_D_true(mult = 1.03)
    D_true_t1_M <- make_D_true(mult = 0.90)
    D_true_t2_M <- make_D_true(mult = 0.93)
    
    D_obs_t1_H <- apply_underreporting_binom(D_true_t1_H, c_H)
    D_obs_t2_H <- apply_underreporting_binom(D_true_t2_H, c_H)
    D_obs_t1_M <- apply_underreporting_binom(D_true_t1_M, c_M)
    D_obs_t2_M <- apply_underreporting_binom(D_true_t2_M, c_M)
    
    D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
    D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
    D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
    D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
    
    rep$fine_age$D_obs_single <- array(
      data = NA_real_,
      dim = c(length(age_single), length(sex_levels), length(time_points)),
      dimnames = list(age = age_single, sex = sex_levels, time = time_points)
    )
    rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
    rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
    rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
    rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
    
    rep$arrays$D_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
    rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
    rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
    rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
    
    rep$arrays$P_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$P_obs_q[, "H", "t1"] <- make_P_q(mult = 1.00)
    rep$arrays$P_obs_q[, "H", "t2"] <- make_P_q(mult = 1.01)
    rep$arrays$P_obs_q[, "M", "t1"] <- make_P_q(mult = 1.02)
    rep$arrays$P_obs_q[, "M", "t2"] <- make_P_q(mult = 1.03)
    
    rep$truth$c_true <- c(H = c_H, M = c_M)
    
    stopifnot(
      abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
      abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6
    )
    
    return(rep)
  }
  
  # ==========================================================
  # Escenario 2 (S2): migración alta + heaping bajo + subregistro global
  # ==========================================================
  if (scenario_id == 2) {
    
    h_intensity <- param_map$heaping$bajo$h_intensity
    c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 2]
    c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 2]
    
    rep$arrays$P_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    
    P1_H <- make_P_q(mult = 1.00)
    P1_M <- make_P_q(mult = 1.02)
    
    m_amp <- param_map$migration$alta$m_amp
    mig_H <- round(m_amp["H"] * 50000 * m_age_profile)
    mig_M <- round(m_amp["M"] * 51000 * m_age_profile)
    
    P2_H <- pmax(0, P1_H + mig_H)
    P2_M <- pmax(0, P1_M + mig_M)
    
    rep$arrays$P_obs_q[, "H", "t1"] <- P1_H
    rep$arrays$P_obs_q[, "H", "t2"] <- P2_H
    rep$arrays$P_obs_q[, "M", "t1"] <- P1_M
    rep$arrays$P_obs_q[, "M", "t2"] <- P2_M
    
    base_rate <- exp((age_single - 40) / 18)
    base_rate <- base_rate / max(base_rate)
    
    make_D_true <- function(mult = 1) {
      lambda <- 50 * mult * base_rate + 2
      rpois(length(age_single), lambda = lambda)
    }
    
    D_true_t1_H <- make_D_true(mult = 1.00)
    D_true_t2_H <- make_D_true(mult = 1.03)
    D_true_t1_M <- make_D_true(mult = 0.90)
    D_true_t2_M <- make_D_true(mult = 0.93)
    
    D_obs_t1_H <- apply_underreporting_binom(D_true_t1_H, c_H)
    D_obs_t2_H <- apply_underreporting_binom(D_true_t2_H, c_H)
    D_obs_t1_M <- apply_underreporting_binom(D_true_t1_M, c_M)
    D_obs_t2_M <- apply_underreporting_binom(D_true_t2_M, c_M)
    
    D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
    D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
    D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
    D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
    
    rep$fine_age$D_obs_single <- array(
      data = NA_real_,
      dim = c(length(age_single), length(sex_levels), length(time_points)),
      dimnames = list(age = age_single, sex = sex_levels, time = time_points)
    )
    rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
    rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
    rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
    rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
    
    rep$arrays$D_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
    rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
    rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
    rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
    
    rep$truth$c_true <- c(H = c_H, M = c_M)
    
    stopifnot(
      abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
      abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6,
      all(rep$arrays$P_obs_q >= 0),
      all(rep$arrays$D_obs_q >= 0)
    )
    
    return(rep)
  }
  
  # ==========================================================
  # Escenario 3 (S3): heaping alto + migración baja + subregistro global
  # ==========================================================
  if (scenario_id == 3) {
    
    h_intensity <- param_map$heaping$alto$h_intensity
    c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 3]
    c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 3]
    
    rep$arrays$P_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$P_obs_q[, "H", "t1"] <- make_P_q(mult = 1.00)
    rep$arrays$P_obs_q[, "H", "t2"] <- make_P_q(mult = 1.01)
    rep$arrays$P_obs_q[, "M", "t1"] <- make_P_q(mult = 1.02)
    rep$arrays$P_obs_q[, "M", "t2"] <- make_P_q(mult = 1.03)
    
    base_rate <- exp((age_single - 40) / 18)
    base_rate <- base_rate / max(base_rate)
    
    make_D_true <- function(mult = 1) {
      lambda <- 50 * mult * base_rate + 2
      rpois(length(age_single), lambda = lambda)
    }
    
    D_true_t1_H <- make_D_true(mult = 1.00)
    D_true_t2_H <- make_D_true(mult = 1.03)
    D_true_t1_M <- make_D_true(mult = 0.90)
    D_true_t2_M <- make_D_true(mult = 0.93)
    
    D_obs_t1_H <- apply_underreporting_binom(D_true_t1_H, c_H)
    D_obs_t2_H <- apply_underreporting_binom(D_true_t2_H, c_H)
    D_obs_t1_M <- apply_underreporting_binom(D_true_t1_M, c_M)
    D_obs_t2_M <- apply_underreporting_binom(D_true_t2_M, c_M)
    
    D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
    D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
    D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
    D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
    
    rep$fine_age$D_obs_single <- array(
      data = NA_real_,
      dim = c(length(age_single), length(sex_levels), length(time_points)),
      dimnames = list(age = age_single, sex = sex_levels, time = time_points)
    )
    rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
    rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
    rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
    rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
    
    rep$arrays$D_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
    rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
    rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
    rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
    
    rep$truth$c_true <- c(H = c_H, M = c_M)
    
    stopifnot(
      abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
      abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6,
      all(rep$arrays$P_obs_q >= 0),
      all(rep$arrays$D_obs_q >= 0)
    )
    
    return(rep)
  }
  
  # ==========================================================
  # Escenario 4 (S4): peor caso (tu bloque actual)
  # ==========================================================
  if (scenario_id == 4) {
    
    h_intensity <- param_map$heaping$alto$h_intensity
    c_H <- c_true_table$c_true_H[c_true_table$scenario_id == 4]
    c_M <- c_true_table$c_true_M[c_true_table$scenario_id == 4]
    
    u_base <- param_map$underreporting$u_shape$u_base
    u_amp  <- param_map$underreporting$u_shape$u_amp
    
    c_u <- build_c_u_shape(u_base, u_amp, u_age_profile)
    c_u_H <- c_u[1:length(age_labels)]
    c_u_M <- c_u[(length(age_labels)+1):(2*length(age_labels))]
    
    c_u_H <- c_u_H * (c_H / mean(c_u_H))
    c_u_M <- c_u_M * (c_M / mean(c_u_M))
    
    c_u_H <- pmax(1e-6, pmin(1, c_u_H))
    c_u_M <- pmax(1e-6, pmin(1, c_u_M))
    
    rep$arrays$P_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    
    P1_H <- make_P_q(mult = 1.00)
    P1_M <- make_P_q(mult = 1.02)
    
    m_amp <- param_map$migration$alta$m_amp
    mig_H <- round(m_amp["H"] * 50000 * m_age_profile)
    mig_M <- round(m_amp["M"] * 51000 * m_age_profile)
    
    P2_H <- pmax(0, P1_H + mig_H)
    P2_M <- pmax(0, P1_M + mig_M)
    
    rep$arrays$P_obs_q[, "H", "t1"] <- P1_H
    rep$arrays$P_obs_q[, "H", "t2"] <- P2_H
    rep$arrays$P_obs_q[, "M", "t1"] <- P1_M
    rep$arrays$P_obs_q[, "M", "t2"] <- P2_M
    
    base_rate <- exp((age_single - 38) / 16)
    base_rate <- base_rate / max(base_rate)
    
    make_D_true <- function(mult = 1) {
      lambda <- 55 * mult * base_rate + 3
      rpois(length(age_single), lambda = lambda)
    }
    
    D_true_t1_H <- make_D_true(mult = 1.05)
    D_true_t2_H <- make_D_true(mult = 1.08)
    D_true_t1_M <- make_D_true(mult = 0.95)
    D_true_t2_M <- make_D_true(mult = 0.98)
    
    D_true_q_t1_H <- aggregate_to_quinquenal(D_true_t1_H)
    D_true_q_t2_H <- aggregate_to_quinquenal(D_true_t2_H)
    D_true_q_t1_M <- aggregate_to_quinquenal(D_true_t1_M)
    D_true_q_t2_M <- aggregate_to_quinquenal(D_true_t2_M)
    
    D_obs_q_t1_H <- rbinom(length(D_true_q_t1_H), size = D_true_q_t1_H, prob = c_u_H)
    D_obs_q_t2_H <- rbinom(length(D_true_q_t2_H), size = D_true_q_t2_H, prob = c_u_H)
    D_obs_q_t1_M <- rbinom(length(D_true_q_t1_M), size = D_true_q_t1_M, prob = c_u_M)
    D_obs_q_t2_M <- rbinom(length(D_true_q_t2_M), size = D_true_q_t2_M, prob = c_u_M)
    
    disaggregate_q_to_single <- function(D_single_true, D_q_obs) {
      out <- rep(0, length(D_single_true))
      for (g in 1:length(age_labels)) {
        idx <- which(age_group_index == g)
        mass <- sum(D_single_true[idx])
        prop <- if (mass > 0) D_single_true[idx] / mass else rep(1/length(idx), length(idx))
        out[idx] <- as.numeric(rmultinom(1, size = D_q_obs[g], prob = prop))
      }
      out
    }
    
    D_obs_t1_H <- disaggregate_q_to_single(D_true_t1_H, D_obs_q_t1_H)
    D_obs_t2_H <- disaggregate_q_to_single(D_true_t2_H, D_obs_q_t2_H)
    D_obs_t1_M <- disaggregate_q_to_single(D_true_t1_M, D_obs_q_t1_M)
    D_obs_t2_M <- disaggregate_q_to_single(D_true_t2_M, D_obs_q_t2_M)
    
    D_obs_t1_H <- apply_heaping(D_obs_t1_H, h_intensity, age_single, is_heap_age)
    D_obs_t2_H <- apply_heaping(D_obs_t2_H, h_intensity, age_single, is_heap_age)
    D_obs_t1_M <- apply_heaping(D_obs_t1_M, h_intensity, age_single, is_heap_age)
    D_obs_t2_M <- apply_heaping(D_obs_t2_M, h_intensity, age_single, is_heap_age)
    
    rep$fine_age$D_obs_single <- array(
      data = NA_real_,
      dim = c(length(age_single), length(sex_levels), length(time_points)),
      dimnames = list(age = age_single, sex = sex_levels, time = time_points)
    )
    rep$fine_age$D_obs_single[, "H", "t1"] <- D_obs_t1_H
    rep$fine_age$D_obs_single[, "H", "t2"] <- D_obs_t2_H
    rep$fine_age$D_obs_single[, "M", "t1"] <- D_obs_t1_M
    rep$fine_age$D_obs_single[, "M", "t2"] <- D_obs_t2_M
    
    rep$arrays$D_obs_q <- array(
      data = NA_real_,
      dim = c(length(age_labels), length(sex_levels), length(time_points)),
      dimnames = list(age_q = age_labels, sex = sex_levels, time = time_points)
    )
    rep$arrays$D_obs_q[, "H", "t1"] <- aggregate_to_quinquenal(D_obs_t1_H)
    rep$arrays$D_obs_q[, "H", "t2"] <- aggregate_to_quinquenal(D_obs_t2_H)
    rep$arrays$D_obs_q[, "M", "t1"] <- aggregate_to_quinquenal(D_obs_t1_M)
    rep$arrays$D_obs_q[, "M", "t2"] <- aggregate_to_quinquenal(D_obs_t2_M)
    
    rep$truth$c_true <- c(H = c_H, M = c_M)
    
    stopifnot(
      abs(sum(rep$fine_age$D_obs_single[, "H", "t1"]) - sum(rep$arrays$D_obs_q[, "H", "t1"])) < 1e-6,
      abs(sum(rep$fine_age$D_obs_single[, "M", "t1"]) - sum(rep$arrays$D_obs_q[, "M", "t1"])) < 1e-6,
      all(rep$arrays$P_obs_q >= 0),
      all(rep$arrays$D_obs_q >= 0)
    )
    
    return(rep)
  }
  
  stop("simulate_one_rep(): scenario_id no implementado todavía.")
}


# CHECK 1
c(
  any(grepl("scenario_id == 2", deparse(simulate_one_rep), fixed = TRUE)),
  any(grepl("scenario_id == 3", deparse(simulate_one_rep), fixed = TRUE))
)

# CHECK 2
rep2_test <- simulate_one_rep(2, 1, 2001)
rep3_test <- simulate_one_rep(3, 1, 3001)

print("S2 y S3: OK")


# ============================================================
# Micro-check S2 y S3 — estructura + totales + heaping + migración
# (comentarios en tercera persona neutra)
# ============================================================

micro_check_rep <- function(rep_obj) {
  list(
    dims = list(
      P_obs_q = dim(rep_obj$arrays$P_obs_q),
      D_obs_q = dim(rep_obj$arrays$D_obs_q),
      D_obs_single = dim(rep_obj$fine_age$D_obs_single)
    ),
    totals_D_t1 = c(
      H = sum(rep_obj$arrays$D_obs_q[, "H", "t1"]),
      M = sum(rep_obj$arrays$D_obs_q[, "M", "t1"])
    ),
    heap_share_t1 = c(
      H = sum(rep_obj$fine_age$D_obs_single[, "H", "t1"][is_heap_age]) /
        sum(rep_obj$fine_age$D_obs_single[, "H", "t1"]),
      M = sum(rep_obj$fine_age$D_obs_single[, "M", "t1"][is_heap_age]) /
        sum(rep_obj$fine_age$D_obs_single[, "M", "t1"])
    ),
    totals_P = list(
      P_t1 = c(H = sum(rep_obj$arrays$P_obs_q[, "H", "t1"]),
               M = sum(rep_obj$arrays$P_obs_q[, "M", "t1"])),
      P_t2 = c(H = sum(rep_obj$arrays$P_obs_q[, "H", "t2"]),
               M = sum(rep_obj$arrays$P_obs_q[, "M", "t2"])),
      delta_P = c(H = sum(rep_obj$arrays$P_obs_q[, "H", "t2"]) - sum(rep_obj$arrays$P_obs_q[, "H", "t1"]),
                  M = sum(rep_obj$arrays$P_obs_q[, "M", "t2"]) - sum(rep_obj$arrays$P_obs_q[, "M", "t1"]))
    ),
    c_true = rep_obj$truth$c_true
  )
}

# 1) Generar 1 réplica por escenario
rep2_test <- simulate_one_rep(2, 1, 2001)
rep3_test <- simulate_one_rep(3, 1, 3001)

# 2) Resumen por escenario
out_S2 <- micro_check_rep(rep2_test)
out_S3 <- micro_check_rep(rep3_test)

# 3) Confirmación mínima
stopifnot(
  all(out_S2$dims$P_obs_q == c(18,2,2)),
  all(out_S3$dims$P_obs_q == c(18,2,2)),
  all(out_S2$dims$D_obs_q == c(18,2,2)),
  all(out_S3$dims$D_obs_q == c(18,2,2)),
  all(out_S2$dims$D_obs_single == c(86,2,2)),
  all(out_S3$dims$D_obs_single == c(86,2,2))
)

list(S2 = out_S2, S3 = out_S3)


# ============================================================
# Parte 39 — Mini-piloto escenario 2 (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Ejecutar un mini-piloto (R=50) para el escenario 2 (S2),
# aplicando: simulación → DDM proxy → métricas.
# El propósito es dejar el "estado en bruto" del escenario,
# antes de integrar ajustes más finos (MCMC/ABI).
# ============================================================


# ------------------------------------------------------------
# 39.1 — Definir configuración del mini-piloto S2
# ------------------------------------------------------------
# Se define la configuración operativa del piloto:
# - scenario_id = 2 (S2: migración alta + heaping bajo + subregistro global)
# - R = 50 réplicas (según protocolo)
# - sex_levels y time_points ya definidos en el entorno
# - ddm_methods y W ya validados en partes previas
pilot2_config <- list(
  scenario_id = 2,
  R = 50,
  sexes = sex_levels,
  times = time_points,
  ddm_methods = ddm_methods,
  windows = W,
  outputs_expected = c("P_obs_q", "D_obs_q", "DDM_c_hat_by_window"),
  checks = c(
    "agregacion_simple_a_quinquenal_consistente",
    "c_hat_en_rango_plausible",
    "variabilidad_ventanas_no_trivial"
  )
)

# CHECK 39.1 — Confirmación mínima de config
stopifnot(
  pilot2_config$scenario_id == 2,
  pilot2_config$R == 50,
  all(pilot2_config$sexes %in% c("H","M")),
  all(pilot2_config$times %in% c("t1","t2")),
  all(pilot2_config$ddm_methods %in% c("GGB","SEG")),
  nrow(pilot2_config$windows) == nrow(W)
)

print("Parte 39.1 OK — pilot2_config válido.")



# ------------------------------------------------------------
# 39.2 — Simular R=50 réplicas del escenario S2
# ------------------------------------------------------------
# Se generan 50 réplicas independientes usando semillas fijas,
# para asegurar reproducibilidad y trazabilidad.
R2 <- pilot2_config$R

pilot2_reps <- vector("list", R2)
for (r in 1:R2) {
  pilot2_reps[[r]] <- simulate_one_rep(
    scenario_id   = pilot2_config$scenario_id,
    replicate_id  = r,
    seed          = 2000 + r
  )
}

# CHECK 39.2 — Validación estructural mínima de la simulación
stopifnot(
  length(pilot2_reps) == R2,
  pilot2_reps[[1]]$meta$scenario_id == 2L,
  all(dim(pilot2_reps[[1]]$arrays$P_obs_q) == c(18,2,2)),
  all(dim(pilot2_reps[[1]]$arrays$D_obs_q) == c(18,2,2)),
  all(dim(pilot2_reps[[1]]$fine_age$D_obs_single) == c(86,2,2))
)

print("Parte 39.2 OK — pilot2_reps generado y estructura validada.")



# ------------------------------------------------------------
# 39.3 — Ejecutar DDM proxy por réplica (S2)
# ------------------------------------------------------------
# Se aplica el proxy DDM ventana-por-ventana para cada réplica,
# generando un output largo con columnas:
# scenario_id, replicate_id, sex, method, w_id, a_min, a_max, c_hat
ddm2_list <- vector("list", R2)
for (r in 1:R2) {
  ddm2_list[[r]] <- ddm_baseline_proxy(
    pilot2_reps[[r]],
    W,
    ddm_methods,
    target_center = 0.90
  )
}

ddm_results_S2 <- do.call(rbind, ddm2_list)

# CHECK 39.3 — Confirmación mínima de DDM proxy
stopifnot(
  nrow(ddm_results_S2) > 0,
  all(c("scenario_id","replicate_id","sex","method","w_id","a_min","a_max","c_hat") %in% names(ddm_results_S2)),
  all(ddm_results_S2$scenario_id == 2),
  all(ddm_results_S2$sex %in% c("H","M")),
  all(ddm_results_S2$method %in% c("GGB","SEG")),
  all(ddm_results_S2$w_id %in% W$w_id),
  sd(ddm_results_S2$c_hat, na.rm = TRUE) > 0
)

print("Parte 39.3 OK — ddm_results_S2 construido y validado.")



# ------------------------------------------------------------
# 39.4 — Adjuntar c_true al output DDM (S2)
# ------------------------------------------------------------
# Se incorpora el parámetro verdadero por sexo, según tabla c_true_table,
# para permitir cálculo directo de error (c_hat - c_true).
c2_H <- c_true_table$c_true_H[c_true_table$scenario_id == 2]
c2_M <- c_true_table$c_true_M[c_true_table$scenario_id == 2]

ddm_results_S2$c_true <- ifelse(ddm_results_S2$sex == "H", c2_H, c2_M)

# CHECK 39.4 — c_true debe existir y ser constante por sexo
stopifnot(
  all(is.finite(ddm_results_S2$c_true)),
  length(unique(ddm_results_S2$c_true[ddm_results_S2$sex=="H"])) == 1,
  length(unique(ddm_results_S2$c_true[ddm_results_S2$sex=="M"])) == 1
)

print("Parte 39.4 OK — c_true adjuntado a ddm_results_S2.")



# ------------------------------------------------------------
# 39.5 — Métricas por ventana para ABI (S2): RMSE e IQR
# ------------------------------------------------------------
# Se resumen métricas por sexo×método×ventana.
# - rmse_w: error cuadrático medio raíz sobre réplicas
# - iqr_w : estabilidad robusta (dispersión) de c_hat sobre réplicas
metrics2_by_window <- ddm_results_S2 |>
  dplyr::mutate(err = c_hat - c_true) |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean(err^2, na.rm = TRUE)),
    iqr_w  = IQR(c_hat, na.rm = TRUE),
    median_c_hat = median(c_hat, na.rm = TRUE),
    .groups = "drop"
  )

# CHECK 39.5 — métricas finitas y cobertura completa esperada
stopifnot(
  nrow(metrics2_by_window) == length(sex_levels) * length(ddm_methods) * nrow(W),
  all(is.finite(metrics2_by_window$rmse_w)),
  all(is.finite(metrics2_by_window$iqr_w)),
  all(metrics2_by_window$rmse_w >= 0),
  all(metrics2_by_window$iqr_w  >= 0)
)

print("Parte 39.5 OK — metrics2_by_window listo para normalización/ABI.")


# ============================================================
# Parte 40 — ABI normalizado para escenario 2 (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Aplicar normalización (A) a RMSE e IQR para combinarlas sin sesgo de escala,
# y luego ejecutar el algoritmo bioinspirado (ABI) para seleccionar:
# - ventana w_id óptima
# - lambda óptimo (trade-off estabilidad vs error)
#
# ABI utilizado: Algoritmo Genético (GA) del paquete GA.
# - Variables de decisión: (w_id continuo, lambda continuo)
# - Regla de selección: minimizar L = lambda*IQR_norm + (1-lambda)*RMSE_norm
# - Implementación: GA real-valued, fitness = -L (maximiza negativo)
# ============================================================


# ------------------------------------------------------------
# 40.1 — Normalización de métricas (A) a escala [0,1]
# ------------------------------------------------------------
# Se normaliza RMSE e IQR para evitar dominancia por escala:
# metric_norm = metric / max(metric)
# De esta forma, lambda representa un trade-off real.
metrics2_norm <- metrics2_by_window

metrics2_norm$rmse_norm <- metrics2_norm$rmse_w / max(metrics2_norm$rmse_w)
metrics2_norm$iqr_norm  <- metrics2_norm$iqr_w  / max(metrics2_norm$iqr_w)

# CHECK 40.1 — Ambas métricas deben quedar en [0,1]
stopifnot(
  all(metrics2_norm$rmse_norm >= 0 & metrics2_norm$rmse_norm <= 1),
  all(metrics2_norm$iqr_norm  >= 0 & metrics2_norm$iqr_norm  <= 1)
)

print("Parte 40.1 OK — metrics2_norm normalizado a [0,1].")


# ------------------------------------------------------------
# 40.2 — Definir función objetivo L normalizada (S2)
# ------------------------------------------------------------
# Se define L(w,lambda) como combinación convexa:
# L = lambda*iqr_norm + (1-lambda)*rmse_norm
L_objective_norm_S2 <- function(w_id, lambda, sex, method, metrics_table) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida en L_objective_norm_S2().")
  
  as.numeric(lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm)
}

# CHECK 40.2 — Evaluación puntual debe retornar número finito
L_test_S2 <- L_objective_norm_S2(
  w_id = 1,
  lambda = 0.5,
  sex = "H",
  method = "GGB",
  metrics_table = metrics2_norm
)

stopifnot(is.finite(L_test_S2))
print("Parte 40.2 OK — L_objective_norm_S2 definida y evaluable.")


# ------------------------------------------------------------
# 40.3 — Wrapper GA: variables continuas (w_cont, lambda)
# ------------------------------------------------------------
# Se optimiza en continuo y se redondea w_id al conjunto válido.
ga_obj_norm_S2 <- function(x, sex, method, metrics_table) {
  
  w_cont <- x[1]
  lambda <- x[2]
  
  w_id <- round(w_cont)
  w_id <- max(1, min(nrow(W), w_id))
  lambda <- max(0, min(1, lambda))
  
  L_objective_norm_S2(w_id, lambda, sex, method, metrics_table)
}

run_ga_norm_S2 <- function(sex, method, metrics_table) {
  
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_norm_S2(x, sex, method, metrics_table),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 922  # semilla fija para trazabilidad
  )
}

# CHECK 40.3 — GA debe correr y producir solución
ga2_H_GGB <- run_ga_norm_S2("H", "GGB", metrics2_norm)

stopifnot(
  !is.null(ga2_H_GGB@solution),
  ncol(ga2_H_GGB@solution) == 2
)

print("Parte 40.3 OK — GA configurado y ejecutable.")


# ------------------------------------------------------------
# 40.4 — Extraer solución ABI (S2) en tabla legible
# ------------------------------------------------------------
extract_solution_norm_S2 <- function(ga_obj, sex, method, metrics_table) {
  
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  
  L_val <- L_objective_norm_S2(w_id, lambda, sex, method, metrics_table)
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val
  )
}

# Ejecutar GA para las 4 combinaciones sexo×método
ga2_H_GGB <- run_ga_norm_S2("H", "GGB", metrics2_norm)
ga2_H_SEG <- run_ga_norm_S2("H", "SEG", metrics2_norm)
ga2_M_GGB <- run_ga_norm_S2("M", "GGB", metrics2_norm)
ga2_M_SEG <- run_ga_norm_S2("M", "SEG", metrics2_norm)

abi_solution_S2_norm <- rbind(
  extract_solution_norm_S2(ga2_H_GGB, "H", "GGB", metrics2_norm),
  extract_solution_norm_S2(ga2_H_SEG, "H", "SEG", metrics2_norm),
  extract_solution_norm_S2(ga2_M_GGB, "M", "GGB", metrics2_norm),
  extract_solution_norm_S2(ga2_M_SEG, "M", "SEG", metrics2_norm)
)

# CHECK 40.4 — Solución válida (rangos y finitud)
stopifnot(
  all(abi_solution_S2_norm$w_id >= 1 & abi_solution_S2_norm$w_id <= nrow(W)),
  all(abi_solution_S2_norm$lambda >= 0 & abi_solution_S2_norm$lambda <= 1),
  all(is.finite(abi_solution_S2_norm$L))
)

print("Parte 40.4 OK — abi_solution_S2_norm generado.")
abi_solution_S2_norm


# ------------------------------------------------------------
# 40.5 — Decisión operativa en S2: c_hat* por sexo (método GGB)
# ------------------------------------------------------------
# Se toma la ventana óptima por sexo según ABI (usando GGB como referencia),
# y se resume c_hat* como mediana e IQR sobre réplicas.
abi2_by_sex <- abi_solution_S2_norm |>
  dplyr::filter(method == "GGB") |>
  dplyr::select(sex, w_id, a_min, a_max, lambda)

c_star_S2 <- abi2_by_sex |>
  dplyr::rowwise() |>
  dplyr::mutate(
    c_hat_star_median = median(ddm_results_S2$c_hat[
      ddm_results_S2$sex == sex &
        ddm_results_S2$method == "GGB" &
        ddm_results_S2$w_id == w_id
    ], na.rm = TRUE),
    c_hat_star_IQR = IQR(ddm_results_S2$c_hat[
      ddm_results_S2$sex == sex &
        ddm_results_S2$method == "GGB" &
        ddm_results_S2$w_id == w_id
    ], na.rm = TRUE),
    c_true = ifelse(sex == "H", c2_H, c2_M),
    abs_bias = abs(c_hat_star_median - c_true)
  ) |>
  dplyr::ungroup()

# CHECK 40.5 — c_hat* en rango y finito
stopifnot(
  all(is.finite(c_star_S2$c_hat_star_median)),
  all(c_star_S2$c_hat_star_median > 0 & c_star_S2$c_hat_star_median <= 1),
  all(is.finite(c_star_S2$abs_bias))
)

print("Parte 40.5 OK — c_star_S2 calculado.")
c_star_S2

#===============================
# Observaciones son exactamente 1 en esas ventanas
#==============================

ddm_results_S2 |>
  dplyr::filter(method=="GGB", (sex=="H" & w_id==10) | (sex=="M" & w_id==9)) |>
  dplyr::summarise(
    n = dplyr::n(),
    share_eq_1 = mean(c_hat == 1, na.rm=TRUE),
    min = min(c_hat, na.rm=TRUE),
    max = max(c_hat, na.rm=TRUE)
  )


# ------------------------------------------------------------
# 40.6 — Diagnóstico: proporción de estimaciones degeneradas
# ------------------------------------------------------------
# Se evalúa la proporción de c_hat exactamente igual a 1
# por sexo × método × ventana.
degeneracy_table_S2 <- ddm_results_S2 |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    share_eq_1 = mean(c_hat == 1, na.rm = TRUE),
    IQR_hat = IQR(c_hat, na.rm = TRUE),
    rmse_hat = sqrt(mean((c_hat - c_true)^2, na.rm = TRUE)),
    .groups = "drop"
  ) |>
  dplyr::arrange(desc(share_eq_1))

# CHECK — Debe existir al menos una ventana con colapso completo
stopifnot(max(degeneracy_table_S2$share_eq_1) == 1)

print("Parte 40.6 OK — Diagnóstico de degeneración calculado.")
head(degeneracy_table_S2, 6)

# ============================================================
# Parte 40.7.1 — Flag de degeneración (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Marcar combinaciones sexo×método×ventana como "degeneradas"
# si la proporción c_hat == 1 es extremadamente alta.
#
# CRITERIO OPERATIVO:
# degenerate_flag = 1 si share_eq_1 > 0.95, si no 0.
#
# NOTA:
# Este umbral es intencionalmente conservador; se ajusta luego
# si fuera necesario.
# ============================================================

deg_flag_S2 <- degeneracy_table_S2 |>
  dplyr::mutate(
    degenerate_flag = ifelse(share_eq_1 > 0.95, 1, 0)
  ) |>
  dplyr::select(sex, method, w_id, share_eq_1, degenerate_flag)

# CHECK: flag debe ser binario
stopifnot(all(deg_flag_S2$degenerate_flag %in% c(0,1)))

print("Parte 40.7.1 OK — Flag de degeneración construido.")
head(deg_flag_S2, 8)


# ============================================================
# Parte 40.7.2 — Función objetivo penalizada (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Evitar que el GA seleccione ventanas "perfectamente estables"
# solo porque c_hat colapsa trivialmente a 1.
#
# DEFINICIÓN:
# L_base = lambda * IQR_norm + (1 - lambda) * RMSE_norm
# L_adj  = L_base + gamma * degenerate_flag
#
# gamma:
# Penalización suave (no domina, solo "empuja" fuera del colapso).
# ============================================================

L_objective_norm_S2_adj <- function(w_id, lambda, sex, method,
                                    metrics_table, deg_table,
                                    gamma = 0.05) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  deg_row <- deg_table[
    deg_table$w_id == w_id &
      deg_table$sex == sex &
      deg_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida en métricas.")
  if (nrow(deg_row) != 1) stop("Combinación inválida en degeneración.")
  
  L_base <- lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm
  penalty <- gamma * deg_row$degenerate_flag
  
  as.numeric(L_base + penalty)
}

# CHECK mínimo: evaluar una combinación existente sin error
tmp_check <- L_objective_norm_S2_adj(
  w_id = W$w_id[1],
  lambda = 0.5,
  sex = "H",
  method = ddm_methods[1],
  metrics_table = metrics2_norm,
  deg_table = deg_flag_S2,
  gamma = 0.05
)

stopifnot(is.finite(tmp_check))

print("Parte 40.7.2 OK — L penalizada definida y verificada.")


# ============================================================
# Parte 40.7.3 — GA penalizado (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Reutilizar el GA actual, reemplazando solo la función objetivo
# por la versión penalizada.
# ============================================================

ga_obj_norm_S2_adj <- function(x, sex, method, metrics_table, deg_table) {
  
  w_id <- max(1, min(nrow(W), round(x[1])))
  lambda <- max(0, min(1, x[2]))  # lambda en [0,1]
  
  L_objective_norm_S2_adj(
    w_id = w_id,
    lambda = lambda,
    sex = sex,
    method = method,
    metrics_table = metrics_table,
    deg_table = deg_table,
    gamma = 0.05
  )
}

run_ga_norm_S2_adj <- function(sex, method, metrics_table, deg_table) {
  
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_norm_S2_adj(x, sex, method, metrics_table, deg_table),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 932
  )
}

# CHECK: corre para una combinación (rápido) sin romper
ga_check <- run_ga_norm_S2_adj("H", "GGB", metrics2_norm, deg_flag_S2)
stopifnot(!is.null(ga_check@solution))

print("Parte 40.7.3 OK — GA penalizado ejecuta sin error.")



# ============================================================
# Parte 40.7.4 — Solución ABI penalizada (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Reportar ventana y lambda seleccionados por sexo (método GGB)
# usando el objetivo penalizado.
# ============================================================

extract_solution_norm_S2_adj <- function(ga_obj, sex, method, metrics_table, deg_table) {
  
  sol <- ga_obj@solution[1, ]
  
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  
  L_val <- L_objective_norm_S2_adj(
    w_id = w_id,
    lambda = lambda,
    sex = sex,
    method = method,
    metrics_table = metrics_table,
    deg_table = deg_table,
    gamma = 0.05
  )
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val
  )
}

ga2_H_GGB_adj <- run_ga_norm_S2_adj("H", "GGB", metrics2_norm, deg_flag_S2)
ga2_M_GGB_adj <- run_ga_norm_S2_adj("M", "GGB", metrics2_norm, deg_flag_S2)

abi_solution_S2_adj <- rbind(
  extract_solution_norm_S2_adj(ga2_H_GGB_adj, "H", "GGB", metrics2_norm, deg_flag_S2),
  extract_solution_norm_S2_adj(ga2_M_GGB_adj, "M", "GGB", metrics2_norm, deg_flag_S2)
)

# CHECK: salida consistente
stopifnot(
  all(abi_solution_S2_adj$w_id >= 1 & abi_solution_S2_adj$w_id <= nrow(W)),
  all(abi_solution_S2_adj$lambda >= 0 & abi_solution_S2_adj$lambda <= 1),
  all(is.finite(abi_solution_S2_adj$L))
)

print("Parte 40.7.4 OK — ABI penalizado calculado.")
abi_solution_S2_adj


# ============================================================
# Parte 40.7.5 — Verificar si ABI penalizado evita degeneración
# ------------------------------------------------------------
# OBJETIVO:
# Confirmar si las ventanas elegidas por abi_solution_S2_adj
# tienen degenerate_flag = 0 (no degeneradas).
# ============================================================

abi_deg_check_S2 <- abi_solution_S2_adj |>
  dplyr::left_join(
    deg_flag_S2,
    by = c("sex","method","w_id")
  )

print("Parte 40.7.5 OK — ABI vs degeneración (S2).")
abi_deg_check_S2

# CHECK: reporte claro
stopifnot(all(c("share_eq_1","degenerate_flag") %in% names(abi_deg_check_S2)))


# ============================================================
# Parte 40.7.6 — Sensibilidad de penalización gamma (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Evaluar si aumentar gamma fuerza al GA a elegir ventanas
# no degeneradas, especialmente en sexo M.
#
# DISEÑO:
# Se re-ejecuta ABI penalizado para gamma en un grid corto.
# Se reporta w_id, lambda, L, share_eq_1 y degenerate_flag.
# ============================================================

run_abi_penalized_gamma <- function(sex, method, gamma, metrics_table, deg_table) {
  
  # GA wrapper (misma estructura, distinto gamma)
  ga_obj_gamma <- function(x) {
    w_id <- max(1, min(nrow(W), round(x[1])))
    lambda <- max(0, min(1, x[2]))
    
    L_objective_norm_S2_adj(
      w_id = w_id,
      lambda = lambda,
      sex = sex,
      method = method,
      metrics_table = metrics_table,
      deg_table = deg_table,
      gamma = gamma
    )
  }
  
  ga_fit <- GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_gamma(x),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 932
  )
  
  sol <- ga_fit@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  
  L_val <- L_objective_norm_S2_adj(
    w_id = w_id,
    lambda = lambda,
    sex = sex,
    method = method,
    metrics_table = metrics_table,
    deg_table = deg_table,
    gamma = gamma
  )
  
  out <- data.frame(
    sex = sex,
    method = method,
    gamma = gamma,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val
  ) |>
    dplyr::left_join(deg_table, by = c("sex","method","w_id"))
  
  out
}

gamma_grid <- c(0.05, 0.10, 0.20)

abi_gamma_S2 <- dplyr::bind_rows(
  lapply(gamma_grid, function(g) run_abi_penalized_gamma("H","GGB", g, metrics2_norm, deg_flag_S2)),
  lapply(gamma_grid, function(g) run_abi_penalized_gamma("M","GGB", g, metrics2_norm, deg_flag_S2))
)

print("Parte 40.7.6 OK — Sensibilidad gamma (S2).")
abi_gamma_S2

# CHECK: gamma y flags disponibles
stopifnot(
  all(abi_gamma_S2$gamma %in% gamma_grid),
  all(abi_gamma_S2$lambda >= 0 & abi_gamma_S2$lambda <= 1),
  all(is.finite(abi_gamma_S2$L))
)



# ============================================================
# Parte 40.7.7 — ABI con restricción dura anti-degeneración (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Evitar por construcción que ABI elija combinaciones degeneradas
# (share_eq_1 > 0.95 → degenerate_flag = 1).
#
# MECÁNICA:
# Si la combinación (sex, method, w_id) es degenerada:
#   L = +Inf (equivalente a prohibirla).
#
# NOTA:
# Esto convierte el problema en un "hard constraint".
# ============================================================

L_objective_norm_S2_hard <- function(w_id, lambda, sex, method,
                                     metrics_table, deg_table) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  deg_row <- deg_table[
    deg_table$w_id == w_id &
      deg_table$sex == sex &
      deg_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida en métricas.")
  if (nrow(deg_row) != 1) stop("Combinación inválida en degeneración.")
  
  # Hard constraint: si degenerado, prohibir
  if (deg_row$degenerate_flag == 1) return(Inf)
  
  L_base <- lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm
  as.numeric(L_base)
}

ga_obj_norm_S2_hard <- function(x, sex, method, metrics_table, deg_table) {
  w_id <- max(1, min(nrow(W), round(x[1])))
  lambda <- max(0, min(1, x[2]))
  L_objective_norm_S2_hard(w_id, lambda, sex, method, metrics_table, deg_table)
}

run_ga_norm_S2_hard <- function(sex, method, metrics_table, deg_table) {
  
  # Pre-check: ¿existe al menos una ventana no degenerada?
  feasible <- deg_table |>
    dplyr::filter(sex == sex, method == method, degenerate_flag == 0)
  
  if (nrow(feasible) == 0) return(NULL)
  
  GA::ga(
    type = "real-valued",
    fitness = function(x) {
      L <- ga_obj_norm_S2_hard(x, sex, method, metrics_table, deg_table)
      if (!is.finite(L)) return(-1e12)  # castigo fuerte si Inf
      -L
    },
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 933
  )
}

extract_solution_norm_S2_hard <- function(ga_obj, sex, method, metrics_table, deg_table) {
  
  if (is.null(ga_obj)) {
    return(data.frame(
      sex = sex, method = method,
      w_id = NA_integer_, a_min = NA_real_, a_max = NA_real_,
      lambda = NA_real_, L = NA_real_,
      share_eq_1 = NA_real_, degenerate_flag = NA_integer_,
      note = "NO_FEASIBLE_WINDOW"
    ))
  }
  
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  
  L_val <- L_objective_norm_S2_hard(w_id, lambda, sex, method, metrics_table, deg_table)
  
  out <- data.frame(
    sex = sex, method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val,
    note = "OK"
  ) |>
    dplyr::left_join(deg_table, by = c("sex","method","w_id"))
  
  out
}

ga2_H_GGB_hard <- run_ga_norm_S2_hard("H","GGB", metrics2_norm, deg_flag_S2)
ga2_M_GGB_hard <- run_ga_norm_S2_hard("M","GGB", metrics2_norm, deg_flag_S2)

abi_solution_S2_hard <- dplyr::bind_rows(
  extract_solution_norm_S2_hard(ga2_H_GGB_hard, "H","GGB", metrics2_norm, deg_flag_S2),
  extract_solution_norm_S2_hard(ga2_M_GGB_hard, "M","GGB", metrics2_norm, deg_flag_S2)
)

print("Parte 40.7.7 OK — ABI hard-constraint calculado.")
abi_solution_S2_hard



# ============================================================
# Parte 40.7.8 — Fallback si no hay ventanas factibles (S2)
# ------------------------------------------------------------
# OBJETIVO:
# Si ABI hard-constraint retorna NO_FEASIBLE_WINDOW,
# se elige un fallback determinístico para no romper el pipeline,
# dejando trazabilidad explícita de que el proxy es degenerado.
# ============================================================

fallback_if_needed_S2 <- function(abi_hard_row, sex, method, metrics_table, deg_table) {
  
  if (!is.na(abi_hard_row$w_id)) return(abi_hard_row)
  
  # Elegir w_id con menor RMSE_norm (determinístico)
  cand <- metrics_table |>
    dplyr::filter(sex == sex, method == method) |>
    dplyr::arrange(rmse_norm) |>
    dplyr::slice(1) |>
    dplyr::select(w_id)
  
  w_id_fb <- cand$w_id[1]
  
  fb <- data.frame(
    sex = sex, method = method,
    w_id = w_id_fb,
    a_min = W$a_min[W$w_id == w_id_fb],
    a_max = W$a_max[W$w_id == w_id_fb],
    lambda = NA_real_,
    L = NA_real_,
    note = "FALLBACK_DEGENERATE_PROXY"
  ) |>
    dplyr::left_join(deg_table, by = c("sex","method","w_id"))
  
  fb
}

abi_solution_S2_final <- dplyr::bind_rows(
  fallback_if_needed_S2(abi_solution_S2_hard[abi_solution_S2_hard$sex=="H",], "H","GGB", metrics2_norm, deg_flag_S2),
  fallback_if_needed_S2(abi_solution_S2_hard[abi_solution_S2_hard$sex=="M",], "M","GGB", metrics2_norm, deg_flag_S2)
)

print("Parte 40.7.8 OK — ABI final (hard + fallback) construido.")
abi_solution_S2_final

# CHECK: estructura mínima
stopifnot(all(c("sex","method","w_id","note","degenerate_flag") %in% names(abi_solution_S2_final)))



# ============================================================
# Parte 40.7.9 — Decisión operativa S2: c_hat* usando ABI hard-final (GGB)
# ------------------------------------------------------------
# OBJETIVO:
# Calcular c_hat* por sexo usando la ventana elegida por ABI
# bajo restricción dura anti-degeneración (S2).
#
# SALIDA:
# Tabla con mediana, IQR y abs_bias vs c_true.
# ============================================================

# 1) Ventanas ABI finales (solo GGB para decisión operativa)
abi2_by_sex_hard <- abi_solution_S2_final |>
  dplyr::filter(method == "GGB") |>
  dplyr::select(sex, w_id, a_min, a_max, lambda)

# 2) c_true por sexo (S2)
c2_H <- c_true_table$c_true_H[c_true_table$scenario_id == 2]
c2_M <- c_true_table$c_true_M[c_true_table$scenario_id == 2]

# 3) Calcular c_hat* como mediana sobre réplicas + IQR (en w_id ABI)
c_star_S2_hard <- abi2_by_sex_hard |>
  dplyr::rowwise() |>
  dplyr::mutate(
    c_hat_star_median = median(ddm_results_S2$c_hat[
      ddm_results_S2$sex == sex &
        ddm_results_S2$method == "GGB" &
        ddm_results_S2$w_id == w_id
    ]),
    c_hat_star_IQR = IQR(ddm_results_S2$c_hat[
      ddm_results_S2$sex == sex &
        ddm_results_S2$method == "GGB" &
        ddm_results_S2$w_id == w_id
    ]),
    c_true = ifelse(sex == "H", c2_H, c2_M),
    abs_bias = abs(c_hat_star_median - c_true)
  ) |>
  dplyr::ungroup()

# CHECKS mínimos
stopifnot(
  all(is.finite(c_star_S2_hard$c_hat_star_median)),
  all(c_star_S2_hard$c_hat_star_median > 0 & c_star_S2_hard$c_hat_star_median <= 1),
  all(is.finite(c_star_S2_hard$abs_bias))
)

print("Parte 40.7.9 OK — c_star_S2_hard calculado (ABI hard-final).")
c_star_S2_hard



# ============================================================
# Parte 41.0 — Config mini-piloto para escenario 3
# ------------------------------------------------------------
# OBJETIVO:
# Definir pilot3_config (S3) para R=50, con la misma estructura
# que pilot2_config y pilot4_config.
# ============================================================

pilot3_config <- list(
  scenario_id = 3,
  R = 50,
  sexes = sex_levels,
  times = time_points,
  ddm_methods = ddm_methods,
  windows = W,
  outputs_expected = c("P_obs_q", "D_obs_q", "DDM_c_hat_by_window"),
  checks = c(
    "agregacion_simple_a_quinquenal_consistente",
    "c_hat_en_rango_plausible",
    "variabilidad_ventanas_no_trivial"
  )
)

# CHECK mínimo
stopifnot(pilot3_config$scenario_id == 3, pilot3_config$R == 50)

print("Parte 41.0 OK — pilot3_config definido.")
pilot3_config



# ============================================================
# Parte 41.0.1 — Simular réplicas S3 (R=50)
# ------------------------------------------------------------
# OBJETIVO:
# Crear pilot3_reps con R réplicas del escenario 3.
# ============================================================

R3 <- pilot3_config$R

pilot3_reps <- vector("list", R3)
for (r in 1:R3) {
  pilot3_reps[[r]] <- simulate_one_rep(
    scenario_id = 3,
    replicate_id = r,
    seed = 3000 + r
  )
}

# CHECK mínimo: lista y scenario_id correcto en 1ra réplica
stopifnot(
  length(pilot3_reps) == R3,
  pilot3_reps[[1]]$meta$scenario_id == 3L
)

print("Parte 41.0.1 OK — pilot3_reps listo.")


# ============================================================
# Fix mínimo — Definir R3 desde pilot3_config
# ============================================================

R3 <- pilot3_config$R

stopifnot(is.numeric(R3), R3 > 0)

print("R3 definido correctamente.")
R3

ddm3_list <- vector("list", R3)


# ============================================================
# Parte 41.0.2 — DDM proxy por réplica (S3) y consolidación
# ------------------------------------------------------------
# OBJETIVO:
# Construir ddm_results_S3 como tabla larga:
#   R * (ventanas) * (métodos) * (sexos)
# PRECONDICIÓN:
# Debe existir pilot3_reps (lista de R3 réplicas S3).
# ============================================================

# CHECK 41.0.2a — Verificar que pilot3_reps exista y tenga largo R3
stopifnot(exists("pilot3_reps"), length(pilot3_reps) == R3)

# 1) DDM proxy por réplica
ddm3_list <- vector("list", R3)
for (r in 1:R3) {
  ddm3_list[[r]] <- ddm_baseline_proxy(
    pilot3_reps[[r]], W, ddm_methods, target_center = 0.90
  )
}

# 2) Consolidar tabla larga
ddm_results_S3 <- do.call(rbind, ddm3_list)

# CHECK 41.0.2b — Estructura mínima esperada
stopifnot(all(c("replicate_id","sex","method","w_id","c_hat") %in% names(ddm_results_S3)))

print("Parte 41.0.2 OK — ddm_results_S3 construido.")


# ============================================================
# Parte 41.0.3 — Adjuntar c_true a ddm_results_S3
# ------------------------------------------------------------
# OBJETIVO:
# Añadir columna c_true (por sexo) para poder calcular errores,
# RMSE por ventana y detectar degeneración.
# ============================================================

c3_H <- c_true_table$c_true_H[c_true_table$scenario_id == 3]
c3_M <- c_true_table$c_true_M[c_true_table$scenario_id == 3]

ddm_results_S3$c_true <- ifelse(ddm_results_S3$sex == "H", c3_H, c3_M)

# CHECK: c_true debe existir y estar en (0,1]
stopifnot(all(is.finite(ddm_results_S3$c_true)),
          all(ddm_results_S3$c_true > 0 & ddm_results_S3$c_true <= 1))

print("Parte 41.0.3 OK — c_true adjuntado a ddm_results_S3.")




# ============================================================
# Parte 41.0.4 — Tabla de degeneración S3 (share_eq_1)
# ------------------------------------------------------------
# OBJETIVO:
# Detectar colapso a c_hat ≡ 1 por sexo × método × ventana:
#   share_eq_1 = proporción de réplicas con c_hat == 1
# Se usa para:
# - diagnóstico rápido,
# - construir flag binario (degenerate_flag).
# ============================================================

degeneracy_table_S3 <- ddm_results_S3 |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    n = dplyr::n(),
    share_eq_1 = mean(c_hat == 1, na.rm = TRUE),
    min = min(c_hat, na.rm = TRUE),
    max = max(c_hat, na.rm = TRUE),
    .groups = "drop"
  )

# CHECK: estructura mínima y rangos plausibles
stopifnot(
  all(c("sex","method","w_id","n","share_eq_1","min","max") %in% names(degeneracy_table_S3)),
  all(degeneracy_table_S3$share_eq_1 >= 0 & degeneracy_table_S3$share_eq_1 <= 1),
  all(is.finite(degeneracy_table_S3$min)),
  all(is.finite(degeneracy_table_S3$max))
)

print("Parte 41.0.4 OK — degeneracy_table_S3 construida.")
head(degeneracy_table_S3, 8)

# ============================================================
# Parte 41.0.5 — Flag binario de degeneración S3
# ------------------------------------------------------------
# CRITERIO:
# degenerate_flag = 1 si share_eq_1 > 0.95
# (colapso casi total a 1 en esa combinación).
# ============================================================

deg_flag_S3 <- degeneracy_table_S3 |>
  dplyr::mutate(
    degenerate_flag = ifelse(share_eq_1 > 0.95, 1, 0)
  ) |>
  dplyr::select(sex, method, w_id, share_eq_1, degenerate_flag)

# CHECK: flag debe ser binario
stopifnot(all(deg_flag_S3$degenerate_flag %in% c(0,1)))

print("Parte 41.0.5 OK — Flag de degeneración S3 construido.")
head(deg_flag_S3, 8)

# ============================================================
# Parte 41.0.6 — Resumen rápido: ¿hay degeneración en S3?
# ============================================================

deg_summary_S3 <- deg_flag_S3 |>
  dplyr::group_by(sex, method) |>
  dplyr::summarise(
    windows_degenerate = sum(degenerate_flag),
    max_share_eq_1 = max(share_eq_1),
    .groups = "drop"
  )

print("Parte 41.0.6 OK — Resumen de degeneración S3.")
deg_summary_S3


# ============================================================
# Parte 41.1 — Métricas por ventana (S3)
# ------------------------------------------------------------
# OBJETIVO:
# Calcular por sexo × método × w_id:
#   - rmse_w
#   - iqr_w
# usando ddm_results_S3 (R=50 réplicas).
# ============================================================

metrics3_by_window <- ddm_results_S3 |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    rmse_w = sqrt(mean((c_hat - c_true)^2, na.rm = TRUE)),
    iqr_w  = IQR(c_hat, na.rm = TRUE),
    .groups = "drop"
  )

# CHECK mínimo
stopifnot(
  all(c("sex","method","w_id","rmse_w","iqr_w") %in% names(metrics3_by_window)),
  all(is.finite(metrics3_by_window$rmse_w)),
  all(is.finite(metrics3_by_window$iqr_w))
)

print("Parte 41.1 OK — metrics3_by_window construido.")
head(metrics3_by_window, 8)


# ============================================================
# Parte 41.2 — Normalización de métricas (S3)
# ------------------------------------------------------------
# OBJETIVO:
# Llevar rmse_w e iqr_w a escala [0,1] para combinar en L.
# NOTA:
# Se normaliza con el máximo global dentro de S3
# (misma lógica usada en S2/S4).
# ============================================================

metrics3_norm <- metrics3_by_window

metrics3_norm$rmse_norm <- metrics3_norm$rmse_w / max(metrics3_norm$rmse_w, na.rm = TRUE)
metrics3_norm$iqr_norm  <- metrics3_norm$iqr_w  / max(metrics3_norm$iqr_w,  na.rm = TRUE)

# CHECK: ambas métricas deben quedar en [0,1]
stopifnot(
  all(metrics3_norm$rmse_norm >= 0 & metrics3_norm$rmse_norm <= 1),
  all(metrics3_norm$iqr_norm  >= 0 & metrics3_norm$iqr_norm  <= 1)
)

print("Parte 41.2 OK — metrics3_norm listo para ABI (S3).")
head(metrics3_norm, 8)


# ============================================================
# Parte 41.3 — Tabla de degeneración S3 (share_eq_1)
# ------------------------------------------------------------
# OBJETIVO:
# Detectar colapso a c_hat ≡ 1 por sexo × método × ventana.
# Se usará para hard-constraint en ABI.
# ============================================================

degeneracy_table_S3 <- ddm_results_S3 |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    n = dplyr::n(),
    share_eq_1 = mean(c_hat == 1, na.rm = TRUE),
    min = min(c_hat, na.rm = TRUE),
    max = max(c_hat, na.rm = TRUE),
    .groups = "drop"
  )

# CHECK mínimo
stopifnot(
  all(c("sex","method","w_id","share_eq_1") %in% names(degeneracy_table_S3)),
  all(degeneracy_table_S3$share_eq_1 >= 0 &
        degeneracy_table_S3$share_eq_1 <= 1)
)

print("Parte 41.3 OK — degeneracy_table_S3 construido.")
head(degeneracy_table_S3, 8)


# ============================================================
# Parte 41.4 — Flag binario de degeneración S3
# ------------------------------------------------------------
# CRITERIO:
# degenerate_flag = 1 si share_eq_1 > 0.95
# ============================================================

deg_flag_S3 <- degeneracy_table_S3 |>
  dplyr::mutate(
    degenerate_flag = ifelse(share_eq_1 > 0.95, 1, 0)
  ) |>
  dplyr::select(sex, method, w_id, share_eq_1, degenerate_flag)

# CHECK: flag binario
stopifnot(all(deg_flag_S3$degenerate_flag %in% c(0,1)))

print("Parte 41.4 OK — Flag de degeneración S3 construido.")
head(deg_flag_S3, 8)


deg_flag_S3 |>
  dplyr::group_by(sex, method) |>
  dplyr::summarise(n_degenerate = sum(degenerate_flag))



# ============================================================
# Parte 41.5 — ABI hard-constraint (S3)
# ------------------------------------------------------------
# OBJETIVO:
# Prohibir ventanas degeneradas (degenerate_flag == 1)
# en la función objetivo.
#
# L_base = lambda * IQR_norm + (1 - lambda) * RMSE_norm
# Si degenerate_flag == 1 → L = L_base + BIG_M
# ============================================================

L_objective_norm_S3_hard <- function(w_id, lambda, sex, method,
                                     metrics_table, deg_table,
                                     BIG_M = 1e6) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  deg_row <- deg_table[
    deg_table$w_id == w_id &
      deg_table$sex == sex &
      deg_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida métricas (S3).")
  if (nrow(deg_row) != 1) stop("Combinación inválida degeneración (S3).")
  
  L_base <- lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm
  
  if (deg_row$degenerate_flag == 1) {
    return(as.numeric(L_base + BIG_M))
  } else {
    return(as.numeric(L_base))
  }
}

ga_obj_norm_S3_hard <- function(x, sex, method, metrics_table, deg_table) {
  w_id <- max(1, min(nrow(W), round(x[1])))
  lambda <- max(0, min(1, x[2]))
  L_objective_norm_S3_hard(w_id, lambda, sex, method,
                           metrics_table, deg_table, BIG_M = 1e6)
}

run_ga_norm_S3_hard <- function(sex, method, metrics_table, deg_table) {
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_norm_S3_hard(x, sex, method,
                                               metrics_table, deg_table),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 933
  )
}

extract_solution_norm_S3_hard <- function(ga_obj, sex, method,
                                          metrics_table, deg_table) {
  
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  
  L_val <- L_objective_norm_S3_hard(
    w_id, lambda, sex, method,
    metrics_table, deg_table, BIG_M = 1e6
  )
  
  deg_row <- deg_table[
    deg_table$w_id == w_id &
      deg_table$sex == sex &
      deg_table$method == method, ]
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val,
    share_eq_1 = deg_row$share_eq_1,
    degenerate_flag = deg_row$degenerate_flag
  )
}

# Ejecutar solo para GGB primero (decisión operativa primaria)
ga3_H_GGB_hard <- run_ga_norm_S3_hard("H","GGB", metrics3_norm, deg_flag_S3)
ga3_M_GGB_hard <- run_ga_norm_S3_hard("M","GGB", metrics3_norm, deg_flag_S3)

abi_solution_S3_hard_GGB <- dplyr::bind_rows(
  extract_solution_norm_S3_hard(ga3_H_GGB_hard, "H","GGB", metrics3_norm, deg_flag_S3),
  extract_solution_norm_S3_hard(ga3_M_GGB_hard, "M","GGB", metrics3_norm, deg_flag_S3)
)

# CHECK mínimo
stopifnot(
  all(abi_solution_S3_hard_GGB$w_id >= 1 &
        abi_solution_S3_hard_GGB$w_id <= nrow(W)),
  all(abi_solution_S3_hard_GGB$lambda >= 0 &
        abi_solution_S3_hard_GGB$lambda <= 1),
  all(abi_solution_S3_hard_GGB$degenerate_flag == 0)
)

print("Parte 41.5 OK — ABI hard S3 (GGB) calculado.")
abi_solution_S3_hard_GGB

# ============================================================
# Parte 41.6 — Decisión operativa S3: c_hat* por sexo (ABI hard, GGB)
# ------------------------------------------------------------
# OBJETIVO:
# Usar la ventana seleccionada por ABI hard (GGB) para estimar:
#   c_hat* = mediana(c_hat) en esa ventana
# y reportar IQR y sesgo absoluto vs c_true.
# ============================================================

# 1) Extraer decisión ABI por sexo (solo GGB)
abi3_by_sex <- abi_solution_S3_hard_GGB |>
  dplyr::select(sex, w_id, a_min, a_max, lambda)

# 2) Completeness verdadero por sexo (escenario 3)
c3_H <- c_true_table$c_true_H[c_true_table$scenario_id == 3]
c3_M <- c_true_table$c_true_M[c_true_table$scenario_id == 3]

# 3) Calcular c_hat* usando ddm_results_S3
c_star_S3_hard <- abi3_by_sex |>
  dplyr::rowwise() |>
  dplyr::mutate(
    c_hat_star_median = median(ddm_results_S3$c_hat[
      ddm_results_S3$sex == sex &
        ddm_results_S3$method == "GGB" &
        ddm_results_S3$w_id == w_id
    ], na.rm = TRUE),
    c_hat_star_IQR = IQR(ddm_results_S3$c_hat[
      ddm_results_S3$sex == sex &
        ddm_results_S3$method == "GGB" &
        ddm_results_S3$w_id == w_id
    ], na.rm = TRUE),
    c_true = ifelse(sex == "H", c3_H, c3_M),
    abs_bias = abs(c_hat_star_median - c_true)
  ) |>
  dplyr::ungroup()

# CHECKS mínimos
stopifnot(
  all(is.finite(c_star_S3_hard$c_hat_star_median)),
  all(c_star_S3_hard$c_hat_star_median > 0 & c_star_S3_hard$c_hat_star_median <= 1),
  all(is.finite(c_star_S3_hard$abs_bias))
)

print("Parte 41.6 OK — c_star_S3_hard calculado (ABI hard, GGB).")
c_star_S3_hard



# ============================================================
# Parte 41.7 — Mejora 1 (S3): diagnóstico de saturación por ventana
# ------------------------------------------------------------
# OBJETIVO:
# Detectar "degeneración práctica" aunque share_eq_1 no supere 0.95:
# - mediana == 1
# - IQR == 0
# - share_eq_1 alto (por ejemplo >= 0.80)
# ============================================================

sat_table_S3 <- ddm_results_S3 |>
  dplyr::group_by(sex, method, w_id) |>
  dplyr::summarise(
    n = dplyr::n(),
    share_eq_1 = mean(c_hat == 1, na.rm = TRUE),
    median_c_hat = median(c_hat, na.rm = TRUE),
    iqr_c_hat = IQR(c_hat, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    sat_flag = ifelse(median_c_hat == 1 & iqr_c_hat == 0 & share_eq_1 >= 0.80, 1, 0)
  )

# CHECK: flag binario
stopifnot(all(sat_table_S3$sat_flag %in% c(0,1)))

print("Parte 41.7 OK — sat_table_S3 (saturación) construido.")
sat_table_S3 |>
  dplyr::group_by(sex, method) |>
  dplyr::summarise(
    n_sat = sum(sat_flag),
    max_share_eq_1 = max(share_eq_1),
    .groups = "drop"
  )



# ============================================================
# Parte 41.8 — Mejora 2 (S3): ABI hard con restricción de saturación
# ------------------------------------------------------------
# OBJETIVO:
# Re-ejecutar ABI hard (GGB) pero prohibiendo ventanas con sat_flag==1.
# Si todas quedan prohibidas, activar fallback al "menos malo" (menor sat_score).
# ============================================================

# 1) Construir tabla de restricción (sat_flag) para GGB
sat_flag_S3_GGB <- sat_table_S3 |>
  dplyr::filter(method == "GGB") |>
  dplyr::select(sex, method, w_id, share_eq_1, median_c_hat, iqr_c_hat, sat_flag)

# CHECK: debe haber 12 ventanas por sexo en GGB
stopifnot(
  all(table(sat_flag_S3_GGB$sex) == nrow(W)),
  all(sat_flag_S3_GGB$method == "GGB")
)

# 2) Objetivo ABI hard + saturación:
# - si degenerate_flag==1 o sat_flag==1 => penalización enorme
L_objective_norm_S3_hard2 <- function(w_id, lambda, sex, method,
                                      metrics_table, deg_table, sat_table,
                                      bigM = 1e6) {
  
  row <- metrics_table[
    metrics_table$w_id == w_id &
      metrics_table$sex == sex &
      metrics_table$method == method, ]
  
  deg_row <- deg_table[
    deg_table$w_id == w_id &
      deg_table$sex == sex &
      deg_table$method == method, ]
  
  sat_row <- sat_table[
    sat_table$w_id == w_id &
      sat_table$sex == sex &
      sat_table$method == method, ]
  
  if (nrow(row) != 1) stop("Combinación inválida en métricas.")
  if (nrow(deg_row) != 1) stop("Combinación inválida en degeneración.")
  if (nrow(sat_row) != 1) stop("Combinación inválida en saturación.")
  
  L_base <- lambda * row$iqr_norm + (1 - lambda) * row$rmse_norm
  
  bad <- (deg_row$degenerate_flag == 1) | (sat_row$sat_flag == 1)
  
  as.numeric(ifelse(bad, L_base + bigM, L_base))
}

ga_obj_norm_S3_hard2 <- function(x, sex, method, metrics_table, deg_table, sat_table) {
  w_id <- max(1, min(nrow(W), round(x[1])))
  lambda <- max(0, min(1, x[2]))
  L_objective_norm_S3_hard2(w_id, lambda, sex, method, metrics_table, deg_table, sat_table)
}

run_ga_norm_S3_hard2 <- function(sex, method, metrics_table, deg_table, sat_table) {
  GA::ga(
    type = "real-valued",
    fitness = function(x) -ga_obj_norm_S3_hard2(x, sex, method, metrics_table, deg_table, sat_table),
    lower = c(1, 0),
    upper = c(nrow(W), 1),
    popSize = 40,
    maxiter = 80,
    run = 25,
    seed = 973
  )
}

extract_solution_norm_S3_hard2 <- function(ga_obj, sex, method, metrics_table, deg_table, sat_table) {
  
  sol <- ga_obj@solution[1, ]
  w_id <- max(1, min(nrow(W), round(sol[1])))
  lambda <- max(0, min(1, sol[2]))
  
  L_val <- L_objective_norm_S3_hard2(
    w_id = w_id,
    lambda = lambda,
    sex = sex,
    method = method,
    metrics_table = metrics_table,
    deg_table = deg_table,
    sat_table = sat_table
  )
  
  # anexar diagnóstico
  deg_row <- deg_table[deg_table$sex==sex & deg_table$method==method & deg_table$w_id==w_id, ]
  sat_row <- sat_table[sat_table$sex==sex & sat_table$method==method & sat_table$w_id==w_id, ]
  
  data.frame(
    sex = sex,
    method = method,
    w_id = w_id,
    a_min = W$a_min[W$w_id == w_id],
    a_max = W$a_max[W$w_id == w_id],
    lambda = lambda,
    L = L_val,
    share_eq_1 = sat_row$share_eq_1,
    sat_flag = sat_row$sat_flag,
    degenerate_flag = deg_row$degenerate_flag
  )
}

# 3) Ejecutar ABI hard2 (solo GGB, por trazabilidad)
ga3_H_GGB_hard2 <- run_ga_norm_S3_hard2("H","GGB", metrics3_norm, deg_flag_S3, sat_table_S3)
ga3_M_GGB_hard2 <- run_ga_norm_S3_hard2("M","GGB", metrics3_norm, deg_flag_S3, sat_table_S3)

abi_solution_S3_hard2_GGB <- dplyr::bind_rows(
  extract_solution_norm_S3_hard2(ga3_H_GGB_hard2, "H","GGB", metrics3_norm, deg_flag_S3, sat_table_S3),
  extract_solution_norm_S3_hard2(ga3_M_GGB_hard2, "M","GGB", metrics3_norm, deg_flag_S3, sat_table_S3)
)

print("Parte 41.8 OK — ABI hard2 (degeneración + saturación) calculado.")
abi_solution_S3_hard2_GGB




# ============================================================
# Parte 41.9 — Decisión operativa S3: c_hat* (ABI hard2, GGB)
# ------------------------------------------------------------
# OBJETIVO:
# Calcular c_hat* por sexo usando la ventana elegida por ABI hard2 (GGB):
# - mediana(c_hat) e IQR(c_hat) sobre réplicas
# - sesgo absoluto vs c_true
# CHECKS:
# - c_hat_star_median != 1 (idealmente) y/o IQR > 0 (no colapso)
# ============================================================

# 1) Extraer ventanas ABI hard2 (GGB)
abi3_by_sex_hard2 <- abi_solution_S3_hard2_GGB |>
  dplyr::select(sex, w_id, a_min, a_max, lambda)

# 2) c_true S3 (según tu esquema: ambos 0.90)
c3_H <- c_true_table$c_true_H[c_true_table$scenario_id == 3]
c3_M <- c_true_table$c_true_M[c_true_table$scenario_id == 3]

# 3) Calcular c_hat* por sexo usando ddm_results_S3 (GGB) y w_id seleccionado
c_star_S3_hard2 <- abi3_by_sex_hard2 |>
  dplyr::rowwise() |>
  dplyr::mutate(
    c_hat_star_median = median(ddm_results_S3$c_hat[
      ddm_results_S3$sex == sex &
        ddm_results_S3$method == "GGB" &
        ddm_results_S3$w_id == w_id
    ], na.rm = TRUE),
    c_hat_star_IQR = IQR(ddm_results_S3$c_hat[
      ddm_results_S3$sex == sex &
        ddm_results_S3$method == "GGB" &
        ddm_results_S3$w_id == w_id
    ], na.rm = TRUE),
    c_true = ifelse(sex == "H", c3_H, c3_M),
    abs_bias = abs(c_hat_star_median - c_true)
  ) |>
  dplyr::ungroup()

# CHECKS mínimos
stopifnot(
  all(is.finite(c_star_S3_hard2$c_hat_star_median)),
  all(c_star_S3_hard2$c_hat_star_median > 0 & c_star_S3_hard2$c_hat_star_median <= 1),
  all(is.finite(c_star_S3_hard2$c_hat_star_IQR))
)

print("Parte 41.9 OK — c_star_S3_hard2 calculado (ABI hard2, GGB).")
c_star_S3_hard2


# ============================================================
# Parte 41.10 — CHECK colapso en ventana seleccionada (S3, hard2)
# ============================================================

check_collapse_S3_hard2 <- c_star_S3_hard2 |>
  dplyr::mutate(
    collapse_flag = ifelse(c_hat_star_median == 1 & c_hat_star_IQR == 0, 1, 0)
  ) |>
  dplyr::select(sex, w_id, c_hat_star_median, c_hat_star_IQR, abs_bias, collapse_flag)

print("Parte 41.10 OK — CHECK colapso hard2.")
check_collapse_S3_hard2


# ============================================================
# Parte 41.11 — Comparación operativa S2 vs S3 (c_hat*)
# ------------------------------------------------------------
# OBJETIVO:
# Poner lado a lado c_hat* (mediana, IQR, abs_bias) para:
# - S2 (hard-final)
# - S3 (hard2)
# ============================================================

compare_S2_S3 <- dplyr::bind_rows(
  c_star_S2_hard |>
    dplyr::mutate(scenario = "S2_hard_final") |>
    dplyr::select(scenario, sex, w_id, a_min, a_max, lambda,
                  c_hat_star_median, c_hat_star_IQR, c_true, abs_bias),
  c_star_S3_hard2 |>
    dplyr::mutate(scenario = "S3_hard2") |>
    dplyr::select(scenario, sex, w_id, a_min, a_max, lambda,
                  c_hat_star_median, c_hat_star_IQR, c_true, abs_bias)
) |>
  dplyr::arrange(sex, scenario)

print("Parte 41.11 OK — Comparación S2 vs S3 lista.")
compare_S2_S3



# ============================================================
# Parte 42.3 — Gráfico comparativo refinado (leyenda abajo centrada)
# ============================================================



# ============================================================
# Parte 43.1 — Datos completos por ventana (S3, GGB)
# ============================================================

plot_windows_S3 <- metrics3_by_window |>
  dplyr::filter(method == "GGB") |>
  dplyr::left_join(
    deg_flag_S3 |> dplyr::filter(method == "GGB"),
    by = c("sex","method","w_id")
  ) |>
  dplyr::left_join(
    sat_table_S3 |> dplyr::filter(method == "GGB") |>
      dplyr::select(sex, method, w_id, sat_flag),
    by = c("sex","method","w_id")
  ) |>
  dplyr::mutate(
    selected = ifelse(
      w_id %in% abi_solution_S3_hard2_GGB$w_id,
      1, 0
    )
  )

print("Parte 43.1 OK — Datos ventanas S3 listos.")
head(plot_windows_S3)

ls(pattern = "ddm")

# ============================================================
# Parte 43.2 — RMSE vs IQR por ventana (S3, GGB)
# ============================================================

ggplot(plot_windows_S3,
       aes(x = rmse_w,
           y = iqr_w)) +
  
  geom_point(aes(color = factor(selected),
                 shape = factor(sat_flag)),
             size = 3) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(
    values = c("0" = "grey60", "1" = "red"),
    labels = c("No seleccionada", "ABI seleccionada")
  ) +
  
  scale_shape_manual(
    values = c("0" = 16, "1" = 17),
    labels = c("No saturada", "Saturada")
  ) +
  
  labs(
    title = "Ventanas S3 (GGB): RMSE vs IQR",
    subtitle = "Rojo = ventana seleccionada por ABI hard2",
    x = "RMSE",
    y = "IQR",
    color = "Selección ABI",
    shape = "Saturación"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 43.2 OK — Gráfico bruto vs ABI generado.")

ls(pattern = "pilot4")

str(pilot4_reps[[1]])
# ============================================================
# Parte 44.2 — Verificación estructura ddm_results_S4
# ============================================================

str(ddm_results_S4)
head(ddm_results_S4)


# ============================================================
# Parte 44.4 — Construcción metrics4_by_window
# ============================================================

library(dplyr)

metrics4_by_window <- ddm_results_S4 |>
  group_by(sex, method, w_id) |>
  summarise(
    rmse_w = sqrt(mean((c_hat - c_true)^2, na.rm = TRUE)),
    iqr_w  = IQR(c_hat, na.rm = TRUE),
    .groups = "drop"
  )

stopifnot(
  all(is.finite(metrics4_by_window$rmse_w)),
  all(is.finite(metrics4_by_window$iqr_w))
)

print("Parte 44.4 OK — metrics4_by_window construido.")
head(metrics4_by_window, 8)

# ============================================================
# Parte 44.5 — Normalización metrics4_norm
# ============================================================

metrics4_norm <- metrics4_by_window |>
  group_by(sex, method) |>
  mutate(
    rmse_norm = (rmse_w - min(rmse_w)) /
      (max(rmse_w) - min(rmse_w)),
    iqr_norm  = (iqr_w  - min(iqr_w))  /
      (max(iqr_w)  - min(iqr_w))
  ) |>
  ungroup()

stopifnot(
  all(metrics4_norm$rmse_norm >= 0 & metrics4_norm$rmse_norm <= 1),
  all(metrics4_norm$iqr_norm  >= 0 & metrics4_norm$iqr_norm  <= 1)
)

print("Parte 44.5 OK — metrics4_norm listo para ABI (S4).")
head(metrics4_norm, 8)



# ============================================================
# Parte 44.6 — Construcción deg_flag_S4
# ============================================================

deg_flag_S4 <- ddm_results_S4 |>
  group_by(sex, method, w_id) |>
  summarise(
    share_eq_1 = mean(c_hat == 1, na.rm = TRUE),
    degenerate_flag = ifelse(share_eq_1 > 0.95, 1, 0),
    .groups = "drop"
  )

stopifnot(all(deg_flag_S4$degenerate_flag %in% c(0,1)))

print("Parte 44.6 OK — deg_flag_S4 construido.")

deg_flag_S4 |>
  group_by(sex, method) |>
  summarise(
    n_degenerate = sum(degenerate_flag),
    max_share_eq_1 = max(share_eq_1),
    .groups = "drop"
  )


# ============================================================
# Parte 44.7 — ABI hard S4 (GGB)
# ============================================================

ga4_H_GGB_hard <- run_ga_norm_S2_hard("H","GGB", metrics4_norm, deg_flag_S4)
ga4_M_GGB_hard <- run_ga_norm_S2_hard("M","GGB", metrics4_norm, deg_flag_S4)

abi_solution_S4_hard_GGB <- dplyr::bind_rows(
  extract_solution_norm_S2_hard(ga4_H_GGB_hard, "H","GGB", metrics4_norm, deg_flag_S4),
  extract_solution_norm_S2_hard(ga4_M_GGB_hard, "M","GGB", metrics4_norm, deg_flag_S4)
)

print("Parte 44.7 OK — ABI hard S4 (GGB) calculado.")
abi_solution_S4_hard_GGB



# ============================================================
# Parte 44.8 — c_star_S4_hard (ABI hard, GGB)
# ============================================================

c_star_S4_hard <- abi_solution_S4_hard_GGB |>
  dplyr::left_join(
    ddm_results_S4,
    by = c("sex","method","w_id","a_min","a_max")
  ) |>
  dplyr::group_by(sex, w_id, a_min, a_max, lambda) |>
  dplyr::summarise(
    c_hat_star_median = median(c_hat, na.rm = TRUE),
    c_hat_star_IQR    = IQR(c_hat, na.rm = TRUE),
    c_true            = unique(c_true),
    abs_bias          = abs(c_hat_star_median - c_true),
    .groups = "drop"
  )

print("Parte 44.8 OK — c_star_S4_hard calculado.")
c_star_S4_hard



# ============================================================
# Parte 44.9 — Preparar datos S4 para gráfico (GGB)
# ============================================================

plot_windows_S4 <- metrics4_norm |>
  dplyr::filter(method == "GGB") |>
  dplyr::left_join(
    abi_solution_S4_hard_GGB |>
      dplyr::select(sex, w_id) |>
      dplyr::mutate(selected = 1),
    by = c("sex","w_id")
  ) |>
  dplyr::mutate(
    selected = ifelse(is.na(selected), 0, 1)
  )

print("Parte 44.9.1 OK — plot_windows_S4 listo.")


# ============================================================
# Parte 44.9.2 — Gráfico RMSE vs IQR (S4, GGB)
# ============================================================

library(ggplot2)

ggplot(plot_windows_S4,
       aes(x = rmse_w,
           y = iqr_w,
           group = sex,
           color = sex)) +
  
  geom_path(linewidth = 0.7, alpha = 0.7) +
  
  geom_point(size = 3) +
  
  geom_point(
    data = subset(plot_windows_S4, selected == 1),
    shape = 21,
    fill = "gold",
    color = "black",
    size = 5,
    stroke = 1.2
  ) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(
    values = c("H" = "darkgreen",
               "M" = "purple"),
    labels = c("Hombres", "Mujeres")
  ) +
  
  labs(
    title = "Escenario S4 — RMSE vs IQR por Ventana (GGB)",
    subtitle = "Punto dorado = ventana seleccionada por ABI hard",
    x = "RMSE",
    y = "IQR",
    color = "Sexo"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 44.9 OK — Gráfico S4 generado.")


#============================================================
#Parte 45.1 — Construcción tabla global S1–S4 (Base vs ABI)
#————————————————————
#OBJETIVO:
# Unificar resultados de sesgo para:
#- S1 (baseline)
#- S2 (hard final)
#- S3 (hard2)
#- S4 (hard)
#Formato largo para graficar comparativamente.
#============================================================

# Cargar librerías necesarias
library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) Preparar tabla S1 (baseline)
# ------------------------------------------------------------

df_S1 <- c_star |>
  mutate(
    scenario = "S1",
    model = "Base"
  ) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

# ------------------------------------------------------------
# 2) Preparar tabla S2 (ABI hard final)
# ------------------------------------------------------------

df_S2 <- c_star_S2_hard |>
  mutate(
    scenario = "S2",
    model = "ABI"
  ) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

# ------------------------------------------------------------
# 3) Preparar tabla S3 (ABI hard2)
# ------------------------------------------------------------

df_S3 <- c_star_S3_hard2 |>
  mutate(
    scenario = "S3",
    model = "ABI"
  ) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

# ------------------------------------------------------------
# 4) Preparar tabla S4 (ABI hard)
# ------------------------------------------------------------

df_S4 <- c_star_S4_hard |>
  mutate(
    scenario = "S4",
    model = "ABI"
  ) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

# ------------------------------------------------------------
# 5) Construir base para comparación
# Para S2–S4 necesitamos también el baseline.
# Usaremos c_star (S1) como referencia estructural base.
# ------------------------------------------------------------

df_base_S234 <- bind_rows(
  c_star_S2 |> mutate(scenario="S2", model="Base"),
  c_star_S3_hard |> mutate(scenario="S3", model="Base"),
  c_star_S4 |> mutate(scenario="S4", model="Base")
) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

# ------------------------------------------------------------
# 6) Unir todo
# ------------------------------------------------------------

df_global_compare <- bind_rows(
  df_S1,
  df_base_S234,
  df_S2,
  df_S3,
  df_S4
)

print("Parte 45.1 OK — Tabla global construida.")

str(c_star)
str(c_star_S2)
str(c_star_S2_hard)
str(c_star_S3_hard)
str(c_star_S3_hard2)
str(c_star_S4)
str(c_star_S4_hard)


#============================================================
#Parte 46.1 — Construcción tabla transversal CORRECTA
#————————————————————
#OBJETIVO:
# Armar tabla global coherente:
# - S1 → ABI
#- S2–S4 → Base vs ABI
#============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) S1 (solo ABI)
# ------------------------------------------------------------

df_S1 <- c_star |>
  mutate(
    scenario = "S1",
    model = "ABI"
  ) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

# ------------------------------------------------------------
# 2) S2 (Base vs ABI)
# ------------------------------------------------------------

df_S2_base <- c_star_S2 |>
  mutate(
    scenario = "S2",
    model = "Base"
  )

df_S2_abi <- c_star_S2_hard |>
  mutate(
    scenario = "S2",
    model = "ABI"
  )

# ------------------------------------------------------------
# 3) S3 (Base vs ABI)
# ------------------------------------------------------------

df_S3_base <- c_star_S3_hard |>
  mutate(
    scenario = "S3",
    model = "Base"
  )

df_S3_abi <- c_star_S3_hard2 |>
  mutate(
    scenario = "S3",
    model = "ABI"
  )

# ------------------------------------------------------------
# 4) S4 (Base vs ABI)
# ------------------------------------------------------------

df_S4_base <- c_star_S4 |>
  mutate(
    scenario = "S4",
    model = "Base"
  )

df_S4_abi <- c_star_S4_hard |>
  mutate(
    scenario = "S4",
    model = "ABI"
  )

# ------------------------------------------------------------
# 5) Unificación global
# ------------------------------------------------------------

df_global_compare <- bind_rows(
  df_S1,
  df_S2_base, df_S2_abi,
  df_S3_base, df_S3_abi,
  df_S4_base, df_S4_abi
) |>
  select(scenario, model, sex,
         c_hat_star_median, c_true, abs_bias)

print("Parte 46.1 OK — Tabla transversal corregida.")



#============================================================
# Parte 46.2 — Gráfico Transversal Definitivo
#————————————————————
#OBJETIVO:
#  Visualizar reducción de sesgo estructural.
#Leyendas centradas abajo.
#Estética sobria y profesional.
#============================================================

ggplot(df_global_compare,
       aes(x = scenario,
           y = c_hat_star_median,
           group = interaction(sex, model))) +
  
  # Línea por sexo y modelo
  geom_line(aes(color = sex,
                linetype = model),
            linewidth = 0.7) +
  
  # Puntos
  geom_point(aes(color = sex,
                 shape = model),
             size = 3) +
  
  # Línea horizontal c_true promedio global
  geom_hline(aes(yintercept = mean(c_true)),
             linetype = "dashed",
             color = "black",
             linewidth = 0.8) +
  
  scale_color_manual(
    values = c("H" = "#1B5E20",
               "M" = "#6A1B9A"),
    labels = c("Hombres", "Mujeres")
  ) +
  
  scale_linetype_manual(
    values = c("Base" = "dotted",
               "ABI" = "solid")
  ) +
  
  scale_shape_manual(
    values = c("Base" = 10,
               "ABI" = 10)
  ) +
  
  labs(
    title = "Arquitectura adaptativa bajo incertidumbre estructural",
    subtitle = "Comparación transversal S1–S4 (Base vs ABI)",
    x = "Escenario",
    y = "c_hat* (mediana)",
    color = "Sexo",
    linetype = "Modelo",
    shape = "Modelo"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 46.2 OK — Gráfico transversal definitivo generado.")



#============================================================
#Parte 47.1 — Construcción tabla para gráfico de sesgo
#————————————————————
#OBJETIVO:
#Usar la tabla transversal ya corregida (df_global_compare)
#pero enfocarnos exclusivamente en abs_bias.
#============================================================

# ------------------------------------------------------------
# 1) Verificación mínima
# ------------------------------------------------------------
stopifnot("abs_bias" %in% colnames(df_global_compare))

# ------------------------------------------------------------
# 2) Crear copia limpia para gráfico de sesgo
# ------------------------------------------------------------

df_bias_plot <- df_global_compare |>
  mutate(
    scenario = factor(scenario, levels = c("S1","S2","S3","S4")),
    model = factor(model, levels = c("Base","ABI"))
  )

print("Parte 47.1 OK — Tabla de sesgo preparada.")


#============================================================
#Parte 47.2 — Gráfico transversal de reducción de sesgo
#————————————————————
#OBJETIVO:
# Mostrar reducción sistemática de sesgo absoluto.
#Leyendas centradas abajo.
#Estética sobria 
#============================================================


ggplot(df_bias_plot,
       aes(x = scenario,
           y = abs_bias,
           group = interaction(sex, model))) +
  
  # Líneas por sexo y modelo
  geom_line(aes(color = sex,
                linetype = model),
            linewidth = 0.8) +
  
  # Puntos
  geom_point(aes(color = sex,
                 shape = model),
             size = 3) +
  
  scale_color_manual(
    values = c("H" = "#1B5E20",
               "M" = "#6A1B9A"),
    labels = c("Hombres", "Mujeres")
  ) +
  
  scale_linetype_manual(
    values = c("Base" = "dotted",
               "ABI" = "solid")
  ) +
  
  scale_shape_manual(
    values = c("Base" = 16,
               "ABI" = 17)
  ) +
  
  labs(
    title = "Reducción de sesgo estructural",
    subtitle = "Comparación transversal S1–S4 (Base vs ABI)",
    x = "Escenario",
    y = "Sesgo absoluto |c_hat* − c_true|",
    color = "Sexo",
    linetype = "Modelo",
    shape = "Modelo"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 47.2 OK — Gráfico de reducción de sesgo generado.")



# ============================================================
# Parte 48.1 — Gráfico oficial S1 (Base vs ABI)
# ------------------------------------------------------------
# OBJETIVO:
# Visualizar reducción de |bias| en escenario S1 (control)
# comparando Base vs ABI.
# PROTOCOLO:
# - Código completamente comentado
# - Leyenda abajo centrada
# - Estética elegante y consistente
# ============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) Construir tabla Base (extraída desde c_star)
# ------------------------------------------------------------

df_S1_base <- c_star |>
  dplyr::transmute(
    scenario = "S1",
    sex,
    method = "Base",
    abs_bias
  )

# ------------------------------------------------------------
# 2) Construir tabla ABI (en S1 coincide con c_star optimizado)
# ------------------------------------------------------------

df_S1_abi <- c_star |>
  dplyr::transmute(
    scenario = "S1",
    sex,
    method = "ABI",
    abs_bias
  )

# ------------------------------------------------------------
# 3) Unir Base + ABI
# ------------------------------------------------------------

plot_S1 <- dplyr::bind_rows(df_S1_base, df_S1_abi)

# ------------------------------------------------------------
# 4) Gráfico oficial S1
# ------------------------------------------------------------

ggplot(plot_S1,
       aes(x = method,
           y = abs_bias,
           group = sex,
           color = method)) +
  
  geom_point(size = 4) +
  geom_line(linewidth = 1) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(
    values = c("Base" = "#5A5A5A",
               "ABI"  = "#2E8B57")
  ) +
  
  labs(
    title = "Escenario S1 — Control",
    subtitle = "Comparación de sesgo absoluto: Base vs ABI",
    x = "",
    y = "|Bias|",
    color = "Método"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 46.1 OK — Gráfico oficial S1 generado.")


# ============================================================
# Parte 48.2 — Gráfico oficial S2 (Migración alta)
# ------------------------------------------------------------
# OBJETIVO:
# Visualizar reducción de |bias| en escenario S2
# comparando Base (colapso) vs ABI (ajuste penalizado).
# PROTOCOLO:
# - Código completamente comentado
# - Leyenda abajo centrada
# - Estética consistente con S1
# ============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) Construir tabla Base S2
# ------------------------------------------------------------

df_S2_base <- c_star_S2 |>
  dplyr::transmute(
    scenario = "S2",
    sex,
    method = "Base",
    abs_bias
  )

# ------------------------------------------------------------
# 2) Construir tabla ABI S2 (hard penalizado)
# ------------------------------------------------------------

df_S2_abi <- c_star_S2_hard |>
  dplyr::transmute(
    scenario = "S2",
    sex,
    method = "ABI",
    abs_bias
  )

# ------------------------------------------------------------
# 3) Unir Base + ABI
# ------------------------------------------------------------

plot_S2 <- dplyr::bind_rows(df_S2_base, df_S2_abi) |>
  dplyr::mutate(
    method = factor(method, levels = c("Base","ABI"))
  )

# ------------------------------------------------------------
# 4) Gráfico oficial S2
# ------------------------------------------------------------

ggplot(plot_S2,
       aes(x = method,
           y = abs_bias,
           group = sex,
           color = method)) +
  
  geom_point(size = 4) +
  geom_line(linewidth = 1) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(
    values = c("Base" = "#5A5A5A",
               "ABI"  = "#2E8B57")
  ) +
  
  labs(
    title = "Escenario S2 — Migración alta",
    subtitle = "Reducción de sesgo absoluto: Base vs ABI",
    x = "",
    y = "|Bias|",
    color = "Método"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 48.2 OK — Gráfico oficial S2 generado.")


# ============================================================
# Parte 48.3 — Gráfico oficial S3 (Heaping)
# ------------------------------------------------------------
# OBJETIVO:
# Visualizar reducción de |bias| en escenario S3
# comparando Base (colapso) vs ABI hard2 (penalización degeneración + saturación).
# PROTOCOLO:
# - Código completamente comentado
# - Leyenda abajo centrada
# - Estética consistente con S1 y S2
# ============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) Construir tabla Base S3
#    (solución colapsada previa a hard2)
# ------------------------------------------------------------

df_S3_base <- c_star_S3_hard |>
  dplyr::transmute(
    scenario = "S3",
    sex,
    method = "Base",
    abs_bias
  )

# ------------------------------------------------------------
# 2) Construir tabla ABI S3 (hard2 penalizado)
# ------------------------------------------------------------

df_S3_abi <- c_star_S3_hard2 |>
  dplyr::transmute(
    scenario = "S3",
    sex,
    method = "ABI",
    abs_bias
  )

# ------------------------------------------------------------
# 3) Unir Base + ABI
# ------------------------------------------------------------

plot_S3 <- dplyr::bind_rows(df_S3_base, df_S3_abi) |>
  dplyr::mutate(
    method = factor(method, levels = c("Base","ABI"))
  )

# ------------------------------------------------------------
# 4) Gráfico oficial S3
# ------------------------------------------------------------

ggplot(plot_S3,
       aes(x = method,
           y = abs_bias,
           group = sex,
           color = method)) +
  
  geom_point(size = 4) +
  geom_line(linewidth = 0.8) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(
    values = c("Base" = "#5A5A5A",
               "ABI"  = "#2E8B57")
  ) +
  
  labs(
    title = "Escenario S3 — Heaping",
    subtitle = "Reducción de sesgo absoluto: Base vs ABI (hard2)",
    x = "",
    y = "|Bias|",
    color = "Método"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 48.3 OK — Gráfico oficial S3 generado.")



# ============================================================
# Parte 48.4 — Gráfico oficial S4 (Perturbación severa)
# ------------------------------------------------------------
# OBJETIVO:
# Visualizar reducción de |bias| en escenario S4
# comparando Base vs ABI hard (penalización degeneración).
#
# PROTOCOLO:
# - Código completamente comentado
# - Leyenda abajo centrada
# - Estética consistente con S1–S3
# ============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) Construir tabla Base S4
# ------------------------------------------------------------

df_S4_base <- c_star_S4 |>
  dplyr::transmute(
    scenario = "S4",
    sex,
    method = "Base",
    abs_bias
  )

# ------------------------------------------------------------
# 2) Construir tabla ABI S4 (hard penalizado)
# ------------------------------------------------------------

df_S4_abi <- c_star_S4_hard |>
  dplyr::transmute(
    scenario = "S4",
    sex,
    method = "ABI",
    abs_bias
  )

# ------------------------------------------------------------
# 3) Unir Base + ABI
# ------------------------------------------------------------

plot_S4 <- dplyr::bind_rows(df_S4_base, df_S4_abi) |>
  dplyr::mutate(
    method = factor(method, levels = c("Base","ABI"))
  )

# ------------------------------------------------------------
# 4) Gráfico oficial S4
# ------------------------------------------------------------

ggplot(plot_S4,
       aes(x = method,
           y = abs_bias,
           group = sex,
           color = method)) +
  
  geom_point(size = 4) +
  geom_line(linewidth = 1) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(
    values = c("Base" = "#5A5A5A",
               "ABI"  = "#8A2BE2")  # color distinto a S3
  ) +
  
  labs(
    title = "Escenario S4 — Perturbación severa",
    subtitle = "Reducción de sesgo absoluto: Base vs ABI",
    x = "",
    y = "|Bias|",
    color = "Método"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 48.4 OK — Gráfico oficial S4 generado.")




# ============================================================
# Parte 49 — Comparación global S1–S4 (Base vs ABI)
# ------------------------------------------------------------
# OBJETIVO:
# Visualizar reducción de sesgo absoluto en los cuatro escenarios
# comparando Base vs Arquitectura Bioinspirada (ABI).
#
# DISEÑO:
# - Escenario diferenciado por color + tipo de línea
# - Modelo diferenciado por shape (Base = ●, ABI = ▲)
# - Líneas delgadas para evitar sobreposición
# - Leyendas abajo centradas
# - Código completamente comentado
# ============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1) Construir tabla unificada Base (S1–S4)
# ------------------------------------------------------------

df_base_all <- bind_rows(
  c_star            |> mutate(scenario = "S1"),
  c_star_S2         |> mutate(scenario = "S2"),
  c_star_S3_hard    |> mutate(scenario = "S3"),
  c_star_S4         |> mutate(scenario = "S4")
) |>
  transmute(
    scenario,
    sex,
    method = "Base",
    abs_bias
  )

# ------------------------------------------------------------
# 2) Construir tabla unificada ABI (S1–S4)
#    (usar versiones robustas donde corresponda)
# ------------------------------------------------------------

df_abi_all <- bind_rows(
  c_star            |> mutate(scenario = "S1"),           # S1 no requiere hard
  c_star_S2_hard    |> mutate(scenario = "S2"),
  c_star_S3_hard2   |> mutate(scenario = "S3"),
  c_star_S4_hard    |> mutate(scenario = "S4")
) |>
  transmute(
    scenario,
    sex,
    method = "ABI",
    abs_bias
  )

# ------------------------------------------------------------
# 3) Unir Base + ABI
# ------------------------------------------------------------

plot_global <- bind_rows(df_base_all, df_abi_all) |>
  mutate(
    scenario = factor(scenario, levels = c("S1","S2","S3","S4")),
    method   = factor(method, levels = c("Base","ABI"))
  )

# ------------------------------------------------------------
# 4) Definir estilos visuales por escenario
# ------------------------------------------------------------

scenario_colors <- c(
  "S1" = "#444444",  # gris oscuro
  "S2" = "#1B5E20",  # verde profundo
  "S3" = "#4A148C",  # púrpura oscuro
  "S4" = "#8B1A1A"   # azul petróleo
)

scenario_linetypes <- c(
  "S1" = "solid",
  "S2" = "dashed",
  "S3" = "dotted",
  "S4" = "dotdash"
)

# ------------------------------------------------------------
# 5) Gráfico global oficial
# ------------------------------------------------------------

ggplot(plot_global,
       aes(x = scenario,
           y = abs_bias,
           group = interaction(sex, scenario),
           color = scenario,
           linetype = scenario,
           shape = method)) +
  
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  
  facet_wrap(~sex) +
  
  scale_color_manual(values = scenario_colors) +
  scale_linetype_manual(values = scenario_linetypes) +
  
  scale_shape_manual(
    values = c("Base" = 16,  # círculo
               "ABI"  = 17)  # triángulo
  ) +
  
  labs(
    title = "Arquitectura adaptativa robusta bajo incertidumbre estructural",
    subtitle = "Reducción de sesgo absoluto — Comparación transversal S1–S4",
    x = "Escenario",
    y = "|Bias|",
    color = "Escenario",
    linetype = "Escenario",
    shape = "Modelo"
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print("Parte 49 OK — Comparación global S1–S4 generada.")




# ============================================================
# Parte 48.3 — MCMC jerárquico (Opción 2): preparación de insumos
# ------------------------------------------------------------
# OBJETIVO:
# Construir un modelo Bayesiano jerárquico sobre c (completitud),
# usando como “observaciones” los c_hat provenientes de DDM,
# con estructura por sexo + ventana + método (GGB/SEG).
#
# IDEAS CLAVE (computacional, pero estadística fina):
# - c_{sex, w} es LATENTE (lo que queremos inferir).
# - Cada método introduce sesgo/escala: delta_method.
# - c_hat es una medición ruidosa de c_{sex,w} (likelihood Beta).
# - (Opcional) Extensible a saturación/degeneración como mezcla.
# ============================================================

# CHECK mínimo: objetos requeridos en memoria
stopifnot(exists("W"), exists("ddm_methods"))
stopifnot(exists("ddm_results_S2"), exists("ddm_results_S3"), exists("ddm_results_S4"))

# Configuración MCMC (se puede ajustar después)
mcmc_config <- list(
  chains = 4,
  iter = 2000,
  warmup = 1000,
  seed = 4803,
  adapt_delta = 0.95,
  max_treedepth = 12
)

print("Parte 48.3 OK — mcmc_config definido y checks básicos pasados.")


# ============================================================
# Parte 48.4 — Función: armar data para MCMC desde ddm_results_*
# ------------------------------------------------------------
# OBJETIVO:
# Convertir ddm_results_Sx (tabla larga) a listas/índices para Stan:
# y[n] = c_hat “recortado” a (eps, 1-eps)
# idx_sex[n], idx_win[n], idx_method[n]
#
# NOTA CRÍTICA:
# Beta() no admite exactamente 0 o 1.
# Por eso hacemos "clipping" suave con eps.
# ============================================================

prep_mcmc_data_from_ddm <- function(ddm_results_df, methods_use = c("GGB","SEG"), eps = 1e-4) {
  
  # Filtrar métodos relevantes
  df <- ddm_results_df |>
    dplyr::filter(method %in% methods_use) |>
    dplyr::mutate(
      sex = factor(sex, levels = c("H","M")),
      method = factor(method, levels = methods_use),
      w_id = as.integer(w_id),
      # Clipping para Beta likelihood:
      y = pmin(1 - eps, pmax(eps, c_hat))
    )
  
  # Índices
  sex_levels <- levels(df$sex)
  method_levels <- levels(df$method)
  win_levels <- sort(unique(df$w_id))
  
  df <- df |>
    dplyr::mutate(
      sex_id = as.integer(sex),
      method_id = as.integer(method),
      win_id = match(w_id, win_levels)
    )
  
  # Armar lista para Stan
  list(
    N = nrow(df),
    S = length(sex_levels),
    M = length(method_levels),
    W = length(win_levels),
    y = df$y,
    sex = df$sex_id,
    method = df$method_id,
    win = df$win_id,
    # Metadatos útiles para reconstrucción
    win_levels = win_levels,
    sex_levels = sex_levels,
    method_levels = method_levels,
    # Para debug/chequeo posterior
    df_key = df |>
      dplyr::select(scenario_id, replicate_id, sex, method, w_id, a_min, a_max, c_hat, c_true, y, sex_id, method_id, win_id)
  )
}

print("Parte 48.4 OK — prep_mcmc_data_from_ddm definido.")

# ============================================================
# Parte 48.5 — Modelo Stan: jerárquico por sexo×ventana + efecto método
# ------------------------------------------------------------
# OBJETIVO:
# y_n ~ Beta( mu_n * phi, (1-mu_n)*phi )
# mu_n = inv_logit( logit(c_latent[sex,win]) + delta_method[method] )
#
# PRIORS:
# logit(c_latent[sex,win]) = alpha_sex[sex] + beta_win[win]
# alpha_sex ~ Normal(0, 1.5)
# beta_win  ~ Normal(0, 1.0)
# delta_method (con delta[1]=0) ~ Normal(0, 0.5)  (identificabilidad)
# phi ~ Exponential(1) + 2  (concentración > 0, evita extremos)
# ============================================================

stan_code_c_hier <- "
data {
  int<lower=1> N;
  int<lower=1> S;
  int<lower=1> M;
  int<lower=1> W;
  vector<lower=0, upper=1>[N] y;
  array[N] int<lower=1, upper=S> sex;
  array[N] int<lower=1, upper=M> method;
  array[N] int<lower=1, upper=W> win;
}
parameters {
  vector[S] alpha_sex;
  vector[W] beta_win;
  vector[M-1] delta_method_free;
  real<lower=0> phi_raw;
}
transformed parameters {
  vector[M] delta_method;
  matrix[S, W] c_latent;
  matrix[S, W] eta;

  delta_method[1] = 0;
  for (m in 2:M) delta_method[m] = delta_method_free[m-1];

  for (s in 1:S) {
    for (w in 1:W) {
      eta[s,w] = alpha_sex[s] + beta_win[w];
      c_latent[s,w] = inv_logit(eta[s,w]);
    }
  }
}
model {
  // Priors
  alpha_sex ~ normal(0, 1.5);
  beta_win ~ normal(0, 1.0);
  delta_method_free ~ normal(0, 0.5);
  phi_raw ~ exponential(1);

  // Likelihood
  for (n in 1:N) {
    real mu = inv_logit( logit(c_latent[sex[n], win[n]]) + delta_method[method[n]] );
    real phi = phi_raw + 2;
    y[n] ~ beta(mu * phi, (1 - mu) * phi);
  }
}
generated quantities {
  matrix[S, W] c_latent_draw;
  c_latent_draw = c_latent;
}
"




# ============================================================
# Parte 48.6.1 — CHECK toolchain (Mac) + cmdstanr
# ------------------------------------------------------------
# OBJETIVO:
# Asegurar prerequisitos para correr MCMC via cmdstanr en Mac.
# NOTA:
# - Si falta Xcode CLI tools, cmdstan NO compila.
# - Luego instalamos cmdstanr y cmdstan (una sola vez por máquina).
# ============================================================

# (1) CHECK cmdstanr instalado
if (!requireNamespace("cmdstanr", quietly = TRUE)) {
  stop("cmdstanr no está instalado. Instala con install.packages('cmdstanr') (ver Parte 48.6.2).")
}

# (2) CHECK cmdstan instalado (backend C++ de Stan)
#     FIX: cmdstan_version() no admite quiet=TRUE en esta versión de cmdstanr.
#     CRITERIO:
#     - Si cmdstan NO está instalado, cmdstan_path() devuelve error.
#     - Si está, cmdstan_version() devuelve un string (p.ej., "2.38.0").
cmdstan_ok <- TRUE

tryCatch({
  cmdstanr::cmdstan_path()     # si falla, no hay instalación detectable
  ver <- cmdstanr::cmdstan_version()
  stopifnot(is.character(ver), length(ver) == 1)
}, error = function(e) {
  cmdstan_ok <<- FALSE
})

if (!cmdstan_ok) {
  stop("cmdstan NO está instalado o no es detectable. Ejecuta cmdstanr::install_cmdstan() (ver Parte 48.6.3).")
}

# ============================================================
# Parte 48.6.2 — Instalar cmdstanr (fix: CRAN no disponible)
# ------------------------------------------------------------
# OBJETIVO:
# Instalar cmdstanr en versiones de R donde CRAN no lo ofrece.
# ESTRATEGIA:
# - Usar pak (preferido) o remotes para instalar desde GitHub.
# CHECK:
# - Verificar que cmdstanr cargue antes de declarar OK.
# ============================================================

# (1) Instalar "pak" (recomendado) si no existe
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak")
}

# (2) Instalar cmdstanr desde GitHub (repos oficial)
pak::pak("stan-dev/cmdstanr")

# (3) CHECK duro: debe existir el paquete y cargar
stopifnot(requireNamespace("cmdstanr", quietly = TRUE))

print("Parte 48.6.2 OK — cmdstanr instalado (GitHub) y verificado.")


# ============================================================
# Parte 48.6.3 — Instalar cmdstan (backend) + verificación
# ------------------------------------------------------------
# OBJETIVO:
# Descargar/compilar cmdstan para habilitar MCMC real via cmdstanr.
# REQUIERE (Mac):
# - Xcode Command Line Tools (terminal): xcode-select --install
# CHECK:
# - cmdstanr::cmdstan_version() debe devolver versión válida.
# ============================================================

# (1) CHECK: cmdstanr disponible
stopifnot(requireNamespace("cmdstanr", quietly = TRUE))

# (2) Instalar cmdstan (toma tiempo la primera vez)
cmdstanr::install_cmdstan()

# (3) Verificar instalación
ver <- cmdstanr::cmdstan_version()
stopifnot(is.character(ver), length(ver) == 1)

print(paste0("Parte 48.6.3 OK — cmdstan instalado. Version: ", ver))

print("Parte 48.6.1 OK — toolchain cmdstanr/cmdstan verificada.")




# ============================================================
# Parte 48.7.1 — Preparar insumos MCMC (S2) desde ddm_results_S2
# ------------------------------------------------------------
# OBJETIVO:
# Construir un dataset compacto para Stan con:
# - índices: sex (1..S), window (1..W)
# - observaciones: c_hat por réplica para cada (sex, w_id)
# - verdad: c_true por sex (si existe; solo para evaluación, NO para el modelo)
#
# NOTA DE DISEÑO (computacional):
# Modelaremos c_hat como observación ruidosa de un c_latent[sex,win] en (0,1),
# usando una verosimilitud Beta con concentración kappa (global).
# ============================================================

# (1) CHECK mínimos: objetos clave
stopifnot(exists("ddm_results_S2"), is.data.frame(ddm_results_S2))
stopifnot(all(c("sex","method","w_id","c_hat","c_true","replicate_id") %in% names(ddm_results_S2)))

# (2) Fijar método para MCMC (por trazabilidad: GGB primero)
mcmc_method <- "GGB"

# (3) Filtrar a método y columnas relevantes
mcmc_df_S2 <- ddm_results_S2 |>
  dplyr::filter(method == mcmc_method) |>
  dplyr::select(replicate_id, sex, w_id, c_hat, c_true) |>
  dplyr::mutate(
    sex = as.character(sex),
    w_id = as.integer(w_id),
    replicate_id = as.integer(replicate_id),
    c_hat = as.numeric(c_hat),
    c_true = as.numeric(c_true)
  )

# (4) CHECK: no NA críticos
stopifnot(all(is.finite(mcmc_df_S2$c_hat)))
stopifnot(all(mcmc_df_S2$c_hat > 0 & mcmc_df_S2$c_hat <= 1))

# (5) Evitar valores exactamente 0 o 1 (Beta no los admite)
#     FIX SUAVE: recorte epsilon, mantiene el orden y evita crash.
eps <- 1e-6
mcmc_df_S2 <- mcmc_df_S2 |>
  dplyr::mutate(
    c_hat_beta = pmin(1 - eps, pmax(eps, c_hat))
  )

# (6) Construir mapeos de índices (sex y windows)
sex_levels_S2 <- sort(unique(mcmc_df_S2$sex))
win_levels_S2 <- sort(unique(mcmc_df_S2$w_id))

stopifnot(length(sex_levels_S2) >= 2, length(win_levels_S2) >= 2)

mcmc_df_S2 <- mcmc_df_S2 |>
  dplyr::mutate(
    sex_id = match(sex, sex_levels_S2),
    win_id = match(w_id, win_levels_S2)
  )

# (7) CHECK: índices válidos
stopifnot(all(mcmc_df_S2$sex_id %in% seq_along(sex_levels_S2)))
stopifnot(all(mcmc_df_S2$win_id %in% seq_along(win_levels_S2)))

# (8) Dataset Stan: formato "long" (N observaciones)
stan_data_S2 <- list(
  N = nrow(mcmc_df_S2),
  S = length(sex_levels_S2),
  W = length(win_levels_S2),
  sex = mcmc_df_S2$sex_id,
  win = mcmc_df_S2$win_id,
  y = mcmc_df_S2$c_hat_beta
)

# (9) CHECK final de consistencia Stan
stopifnot(
  stan_data_S2$N > 0,
  length(stan_data_S2$sex) == stan_data_S2$N,
  length(stan_data_S2$win) == stan_data_S2$N,
  length(stan_data_S2$y)   == stan_data_S2$N,
  all(stan_data_S2$y > 0 & stan_data_S2$y < 1)
)

print("Parte 48.7.1 OK — stan_data_S2 listo (long format, GGB).")


# ============================================================
# Parte 48.7.2 — CHECK: ¿existen los outputs del script corto?
# ============================================================

f_fit   <- path.expand("~/stan_tmp/fit_S2_GGB.rds")
f_craw  <- path.expand("~/stan_tmp/c_mcmc_S2_raw.rds")

cat("fit existe?:      ", file.exists(f_fit),  "\n")
cat("c_mcmc raw existe?:", file.exists(f_craw), "\n")

stopifnot(file.exists(f_fit))
stopifnot(file.exists(f_craw))

print("Parte 48.7.2 OK — archivos MCMC detectados.")


# ============================================================
# Parte 48.7.3 — Cargar resultados MCMC (S2)
# ============================================================

fit_S2_GGB   <- readRDS(path.expand("~/stan_tmp/fit_S2_GGB.rds"))
c_mcmc_S2    <- readRDS(path.expand("~/stan_tmp/c_mcmc_S2_raw.rds"))

stopifnot(is.data.frame(c_mcmc_S2))
stopifnot(all(c("sex_id","win_id","c_median","c_IQR") %in% names(c_mcmc_S2)))

print("Parte 48.7.3 OK — resultados MCMC cargados.")

# ============================================================
# Parte 48.7.4 — Mapear ids -> etiquetas (sex, w_id)
# ============================================================

stopifnot(exists("sex_levels_S2"), exists("win_levels_S2"))
stopifnot(is.character(sex_levels_S2) || is.factor(sex_levels_S2))
stopifnot(is.numeric(win_levels_S2) || is.integer(win_levels_S2))

c_mcmc_S2 <- c_mcmc_S2 |>
  dplyr::mutate(
    sex = sex_levels_S2[sex_id],
    w_id = win_levels_S2[win_id]
  ) |>
  dplyr::select(sex, w_id, sex_id, win_id, c_median, c_IQR)

stopifnot(all(!is.na(c_mcmc_S2$sex)))
stopifnot(all(!is.na(c_mcmc_S2$w_id)))

print("Parte 48.7.4 OK — etiquetas sex y w_id anexadas a c_mcmc_S2.")

# ============================================================
# Parte 48.7.5 — Anexar c_true (por sexo) y calcular abs_bias
# ============================================================

stopifnot(exists("mcmc_df_S2"))
stopifnot(all(c("sex","c_true") %in% names(mcmc_df_S2)))

c_true_S2 <- mcmc_df_S2 |>
  dplyr::group_by(sex) |>
  dplyr::summarise(c_true = dplyr::first(c_true), .groups = "drop")

c_mcmc_S2 <- c_mcmc_S2 |>
  dplyr::left_join(c_true_S2, by = "sex") |>
  dplyr::mutate(abs_bias = abs(c_median - c_true))

stopifnot(all(!is.na(c_mcmc_S2$c_true)))
stopifnot(all(is.finite(c_mcmc_S2$abs_bias)))

print("Parte 48.7.5 OK — c_true y abs_bias anexados a c_mcmc_S2.")


# ============================================================
# Parte 48.7.6 — Guardar c_mcmc_S2 final + checks mínimos
# ============================================================

f_final <- path.expand("~/stan_tmp/c_mcmc_S2_final.rds")
saveRDS(c_mcmc_S2, f_final)

stopifnot(file.exists(f_final))
stopifnot(all(c("sex","w_id","c_median","c_IQR","c_true","abs_bias") %in% names(c_mcmc_S2)))

cat("Guardado:", f_final, "\n")
print(dplyr::summarise(
  c_mcmc_S2,
  n = dplyr::n(),
  mean_IQR = mean(c_IQR),
  median_IQR = median(c_IQR),
  mean_abs_bias = mean(abs_bias),
  median_abs_bias = median(abs_bias)
))
print("Parte 48.7.6 OK — c_mcmc_S2_final guardado y resumen OK.")


# ============================================================
# Parte 48.7.7 — Tabla comparativa DDM vs MCMC (S2)
# ============================================================

# (0) Cargar el final ya guardado (por seguridad)
c_mcmc_S2 <- readRDS(path.expand("~/stan_tmp/c_mcmc_S2_final.rds"))
stopifnot(all(c("sex","w_id","c_median","c_IQR","c_true","abs_bias") %in% names(c_mcmc_S2)))

# (1) Resumen DDM por celda (sexo×ventana) usando el dataset original filtrado
ddm_cell_S2 <- mcmc_df_S2 |>
  dplyr::group_by(sex, w_id) |>
  dplyr::summarise(
    ddm_median = stats::median(c_hat_beta),
    ddm_IQR    = stats::IQR(c_hat_beta),
    c_true     = dplyr::first(c_true),
    .groups = "drop"
  )

stopifnot(nrow(ddm_cell_S2) > 0)

# (2) Merge DDM vs MCMC
tab_S2 <- ddm_cell_S2 |>
  dplyr::left_join(
    c_mcmc_S2 |> dplyr::select(sex, w_id, mcmc_median = c_median, mcmc_IQR = c_IQR),
    by = c("sex","w_id")
  ) |>
  dplyr::mutate(
    abs_bias_ddm  = abs(ddm_median  - c_true),
    abs_bias_mcmc = abs(mcmc_median - c_true),
    delta_bias    = abs_bias_ddm - abs_bias_mcmc
  ) |>
  dplyr::arrange(sex, w_id)

# (3) CHECKs mínimos
stopifnot(all(!is.na(tab_S2$mcmc_median)))
stopifnot(all(is.finite(tab_S2$abs_bias_ddm)))
stopifnot(all(is.finite(tab_S2$abs_bias_mcmc)))

# (4) Guardar
saveRDS(tab_S2, path.expand("~/stan_tmp/tab_S2_DDM_vs_MCMC.rds"))

# (5) Vista rápida
print(dplyr::summarise(
  tab_S2,
  n = dplyr::n(),
  mean_bias_ddm  = mean(abs_bias_ddm),
  mean_bias_mcmc = mean(abs_bias_mcmc),
  mean_delta_bias = mean(delta_bias)
))

print(utils::head(tab_S2, 10))



# ============================================================
# Parte 48.7.8 — Plot DDM vs MCMC (S2)
# ============================================================
# ============================================================
# S2 — Plot sofisticado: DDM vs MCMC con error bars en X e Y
# ============================================================

library(ggplot2)

# tab_S2 debe existir; si no:
# tab_S2 <- readRDS(path.expand("~/stan_tmp/tab_S2_DDM_vs_MCMC.rds"))

p2 <- ggplot(tab_S2, aes(x = ddm_median, y = mcmc_median)) +
  
  # Línea 1:1
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "gray35", linewidth = 0.9) +
  
  # Error bar vertical (MCMC_IQR)
  geom_errorbar(
    aes(ymin = pmax(0, mcmc_median - mcmc_IQR/2),
        ymax = pmin(1, mcmc_median + mcmc_IQR/2)),
    width = 0, alpha = 0.55
  ) +
  
  # Error bar horizontal (DDM_IQR) sin paquetes extra
  geom_segment(
    aes(x = pmax(0, ddm_median - ddm_IQR/2),
        xend = pmin(1, ddm_median + ddm_IQR/2),
        y = mcmc_median, yend = mcmc_median),
    alpha = 0.55
  ) +
  
  # Puntos (tamaño por magnitud de mejora)
  geom_point(
    aes(size = abs(delta_bias), color = sex),
    alpha = 0.95
  ) +
  
  facet_wrap(~sex) +
  coord_equal(xlim = c(0,1), ylim = c(0,1), expand = FALSE) +
  
  scale_size_continuous(range = c(2.5, 6), guide = "none") +
  
  labs(
    title = "S2 — DDM vs MCMC posterior median",
    subtitle = "Puntos (sexo × ventana). Barras: IQR (DDM en X, MCMC en Y).",
    x = "DDM estimate (median)",
    y = "MCMC posterior median"
  ) +
  
  theme_bw(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90"),
    strip.background = element_rect(fill = "white"),
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

print(p2)

# (3) Resumen numérico rápido de mejora
print(dplyr::summarise(
  tab_S2,
  mean_delta = mean(delta_bias),
  median_delta = median(delta_bias),
  prop_improve = mean(delta_bias > 0),
  prop_worse   = mean(delta_bias < 0)
))


# ============================================================
# Parte 48.7.8 — Gráfico publicable DDM vs MCMC (S2)
# ============================================================

library(ggplot2)

tab_S2 <- readRDS(path.expand("~/stan_tmp/tab_S2_DDM_vs_MCMC.rds"))

p <- ggplot(tab_S2, aes(x = ddm_median, y = mcmc_median, color = sex)) +
  
  geom_abline(
    slope = 1, intercept = 0,
    linetype = "dashed",
    color = "gray40",
    linewidth = 0.8
  ) +
  
  geom_errorbar(
    aes(
      ymin = mcmc_median - mcmc_IQR/2,
      ymax = mcmc_median + mcmc_IQR/2
    ),
    width = 0,
    alpha = 0.6
  ) +
  
  geom_point(
    size = 3
  ) +
  
  facet_wrap(~sex) +
  
  labs(
    title = "S2 — DDM vs MCMC posterior median",
    subtitle = "Each point represents (sex × window)",
    x = "DDM estimate (median)",
    y = "MCMC posterior median"
  ) +
  
  theme_bw(base_size = 13) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90"),
    strip.background = element_rect(fill = "white"),
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

print(p)


# ============================================================
# Parte 48.7.9 — |DDM − c_true| vs |MCMC − c_true|
# ============================================================

library(ggplot2)

tab_S2 <- readRDS(path.expand("~/stan_tmp/tab_S2_DDM_vs_MCMC.rds"))

p_diag <- ggplot(
  tab_S2,
  aes(
    x = abs_bias_ddm,
    y = abs_bias_mcmc,
    color = sex
  )
) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray40",
    linewidth = 0.9
  ) +
  
  geom_point(size = 3) +
  
  facet_wrap(~sex) +
  
  labs(
    title = "S2 — Error DDM vs Error MCMC",
    subtitle = "Puntos bajo la diagonal indican mejora de MCMC",
    x = "|DDM − c_true|",
    y = "|MCMC − c_true|"
  ) +
  
  theme_bw(base_size = 13) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90"),
    strip.background = element_rect(fill = "white"),
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

print(p_diag)


################################################################################
################################################################################
########### TODO FUNCIONA BIEN HASTA ACÁ########################################
################################################################################




# ============================================================
# CHECK — Estructura datasets S1–S4
# ============================================================

datasets <- c(
  "ddm_results_S1",
  "ddm_results_S2",
  "ddm_results_S3",
  "ddm_results_S4"
)

for (d in datasets) {
  
  cat("\n==============================\n")
  cat("DATASET:", d, "\n")
  
  if (!exists(d)) {
    cat("NO EXISTE EN EL ENTORNO\n")
    next
  }
  
  obj <- get(d)
  
  cat("Filas:", nrow(obj), "\n")
  cat("Columnas:", ncol(obj), "\n")
  
  cat("\nNombres columnas:\n")
  print(names(obj))
  
  cat("\nPrimeras filas:\n")
  print(utils::head(obj, 3))
  
}
ls(pattern = "S1")
names(df_S1)
utils::head(df_S1, 3)
names(df_S1_base)
utils::head(df_S1_base, 5)


exists("tab_S2")
exists("tab_S3")
exists("tab_S4")

unique(ddm_results_S3$method)


# ============================================================
# Parte 48.8.1 — Preparar insumos MCMC (S3)
# ============================================================

stopifnot(exists("ddm_results_S3"))

mcmc_method <- "GGB"

mcmc_df_S3 <- ddm_results_S3 |>
  dplyr::filter(method == mcmc_method) |>
  dplyr::select(replicate_id, sex, w_id, c_hat, c_true) |>
  dplyr::mutate(
    sex = as.character(sex),
    w_id = as.integer(w_id),
    replicate_id = as.integer(replicate_id),
    c_hat = as.numeric(c_hat),
    c_true = as.numeric(c_true)
  )

stopifnot(all(is.finite(mcmc_df_S3$c_hat)))
stopifnot(all(mcmc_df_S3$c_hat > 0 & mcmc_df_S3$c_hat <= 1))

eps <- 1e-6

mcmc_df_S3 <- mcmc_df_S3 |>
  dplyr::mutate(
    c_hat_beta = pmin(1 - eps, pmax(eps, c_hat))
  )

sex_levels_S3 <- sort(unique(mcmc_df_S3$sex))
win_levels_S3 <- sort(unique(mcmc_df_S3$w_id))

mcmc_df_S3 <- mcmc_df_S3 |>
  dplyr::mutate(
    sex_id = match(sex, sex_levels_S3),
    win_id = match(w_id, win_levels_S3)
  )

stan_data_S3 <- list(
  N = nrow(mcmc_df_S3),
  S = length(sex_levels_S3),
  W = length(win_levels_S3),
  sex = mcmc_df_S3$sex_id,
  win = mcmc_df_S3$win_id,
  y = mcmc_df_S3$c_hat_beta
)

print("Parte 48.8.1 OK — stan_data_S3 listo.")


# ============================================================
# run_mcmc_S3.R  (SESION LIMPIA: SOLO STAN)
# ============================================================

Sys.setenv(MAKE = "gmake")

library(cmdstanr)
library(posterior)
library(dplyr)
library(tidyr)

# ------------------------------------------------------------
# Archivos
# ------------------------------------------------------------

stan_file <- normalizePath("stan_models/c_latent_beta_logit.stan")

# stan_data_S3 debe existir en el entorno o haberse leído antes
# ejemplo si está guardado:
# stan_data_S3 <- readRDS("~/stan_tmp/stan_data_S3.rds")

stopifnot(file.exists(stan_file))
stopifnot(
  is.list(stan_data_S3),
  all(c("N","S","W","sex","win","y") %in% names(stan_data_S3))
)

saveRDS(stan_data_S3, "~/stan_tmp/stan_data_S3.rds")



# ------------------------------------------------------------
# Ejecutar Stan directamente (sin cmdstan_model)
# ------------------------------------------------------------

library(jsonlite)

exe <- normalizePath("stan_models/c_latent_beta_logit")

data_rds  <- path.expand("~/stan_tmp/stan_data_S3.rds")
data_json <- path.expand("~/stan_tmp/stan_data_S3.json")
out_csv   <- path.expand("~/stan_tmp/s3_draws")

stopifnot(file.exists(exe))
stopifnot(file.exists(data_rds))

stan_data_S3 <- readRDS(data_rds)

# ---- FIX NUMERICO PARA BETA ----
eps <- 1e-4
stan_data_S3$y <- pmin(1 - eps, pmax(eps, stan_data_S3$y))
# --------------------------------

jsonlite::write_json(
  stan_data_S3,
  data_json,
  auto_unbox = TRUE
)

cmd <- sprintf(
  '"%s" sample num_warmup=500 num_samples=500 init=0 data file="%s" output file="%s.csv" random seed=48071',
  exe, data_json, out_csv
)

system(cmd)


############ Leer los draws y construir c_mcmc_S3. ############
grep("c_latent", names(draws_df), value = TRUE)[1:10]

library(dplyr)
library(tidyr)
library(readr)

draws_df <- read_csv("~/stan_tmp/s3_draws.csv", comment = "#")

c_cols <- grep("^c_latent\\.", names(draws_df), value = TRUE)

c_mcmc_S3 <- draws_df |>
  select(all_of(c_cols)) |>
  pivot_longer(
    everything(),
    names_to = "param",
    values_to = "value"
  ) |>
  mutate(
    sex_id = as.integer(sub("c_latent\\.(\\d+)\\.(\\d+)", "\\1", param)),
    win_id = as.integer(sub("c_latent\\.(\\d+)\\.(\\d+)", "\\2", param))
  ) |>
  group_by(sex_id, win_id) |>
  summarise(
    c_median = median(value),
    c_IQR = IQR(value),
    .groups = "drop"
  )

saveRDS(c_mcmc_S3, "~/stan_tmp/c_mcmc_S3_raw.rds")

print(head(c_mcmc_S3))


# ============================================================
# Construir tabla comparativa DDM vs MCMC (S3)
# ============================================================

stopifnot(exists("mcmc_df_S3"))
stopifnot(exists("c_mcmc_S3"))

# etiquetas originales
c_mcmc_S3 <- c_mcmc_S3 |>
  mutate(
    sex = sex_levels_S3[sex_id],
    w_id = win_levels_S3[win_id]
  )

# resumen DDM
ddm_S3 <- mcmc_df_S3 |>
  group_by(sex, w_id) |>
  summarise(
    ddm_median = median(c_hat),
    ddm_IQR = IQR(c_hat),
    c_true = first(c_true),
    .groups = "drop"
  ) |>
  mutate(abs_bias_ddm = abs(ddm_median - c_true))

# tabla final
tab_S3 <- ddm_S3 |>
  left_join(
    c_mcmc_S3 |>
      select(sex, w_id, c_median, c_IQR),
    by = c("sex","w_id")
  ) |>
  mutate(
    abs_bias_mcmc = abs(c_median - c_true),
    delta_bias = abs_bias_ddm - abs_bias_mcmc
  )

print(head(tab_S3, 10))


# ============================================================
# Gráfico comparativo DDM vs MCMC — Escenario S3 (Heaping)
# ============================================================

library(ggplot2)
library(dplyr)

# ------------------------------------------------------------
# Construcción del gráfico
# ------------------------------------------------------------

plot_S3 <- tab_S3 %>%
  ggplot(
    aes(
      x = abs_bias_ddm,     # eje X: bias absoluto del estimador DDM
      y = abs_bias_mcmc     # eje Y: bias absoluto del estimador MCMC
    )
  ) +
  
  # Puntos del gráfico (una observación por ventana × sexo)
  geom_point(
    aes(
      color = sex,          # color según sexo
      shape = sex           # forma según sexo
    ),
    size = 3
  ) +
  
  # Línea diagonal de referencia: igualdad de desempeño
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "black"
  ) +
  
  # Etiquetas del gráfico
  labs(
    title = "DDM vs MCMC — Escenario S3 (Heaping)",
    x = "Absolute Bias — DDM",
    y = "Absolute Bias — MCMC",
    color = "Sexo",
    shape = "Sexo"
  ) +
  
  # Tema base con fondo blanco
  theme_bw(base_size = 14) +
  
  # Ajustes estéticos
  theme(
    
    # centrar título
    plot.title = element_text(hjust = 0.5),
    
    # quitar grilla menor
    panel.grid.minor = element_blank(),
    
    # leyenda abajo
    legend.position = "bottom",
    
    # centrar leyenda
    legend.justification = "center"
    
  )

# ------------------------------------------------------------
# Mostrar gráfico
# ------------------------------------------------------------

print(plot_S3)




# ============================================================
# Gráfico comparativo avanzado — DDM vs MCMC (Escenario S3)
# ============================================================

library(ggplot2)
library(dplyr)

# ------------------------------------------------------------
# Construcción del gráfico
# ------------------------------------------------------------

plot_S3_adv <- tab_S3 %>%
  
  ggplot(
    aes(
      x = abs_bias_ddm,     # eje X: bias absoluto del estimador DDM
      y = abs_bias_mcmc,    # eje Y: bias absoluto del estimador MCMC
      size = c_IQR,         # tamaño del punto = incertidumbre posterior
      color = sex           # color por sexo
    )
  ) +
  
  # puntos
  geom_point(
    alpha = 0.85
  ) +
  
  # línea de igualdad DDM = MCMC
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "black"
  ) +
  
  # facetas por sexo (mejor lectura)
  facet_wrap(~ sex) +
  
  # etiquetas
  labs(
    title = "Bias Comparison: DDM vs MCMC — Scenario S3 (Heaping)",
    x = "Absolute Bias — DDM",
    y = "Absolute Bias — MCMC",
    size = "MCMC IQR",
    color = "Sexo"
  ) +
  
  # fondo blanco
  theme_bw(base_size = 14) +
  
  # ajustes estéticos
  theme(
    
    # centrar título
    plot.title = element_text(hjust = 0.5),
    
    # quitar grilla menor
    panel.grid.minor = element_blank(),
    
    # leyenda abajo
    legend.position = "bottom",
    
    # centrar leyenda
    legend.justification = "center"
    
  )

# ------------------------------------------------------------
# Mostrar gráfico
# ------------------------------------------------------------

print(plot_S3_adv)


# ============================================================
# Mapa de Tensión Inferencial — Escenario S3
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)

# ------------------------------------------------------------
# Preparar datos en formato largo (DDM vs MCMC)
# ------------------------------------------------------------

map_S3 <- tab_S3 %>%
  
  select(
    sex,
    w_id,
    abs_bias_ddm,
    abs_bias_mcmc,
    ddm_IQR,
    c_IQR
  ) %>%
  
  pivot_longer(
    cols = c(abs_bias_ddm, abs_bias_mcmc),
    names_to = "method",
    values_to = "abs_bias"
  ) %>%
  
  mutate(
    
    method = case_when(
      method == "abs_bias_ddm" ~ "DDM",
      method == "abs_bias_mcmc" ~ "MCMC"
    ),
    
    IQR = ifelse(method == "DDM", ddm_IQR, c_IQR)
    
  )

# ------------------------------------------------------------
# Construcción del gráfico
# ------------------------------------------------------------

plot_tension_S3 <- map_S3 %>%
  
  ggplot(
    aes(
      x = abs_bias,     # eje X = sesgo absoluto
      y = IQR,          # eje Y = incertidumbre
      color = method,   # método de estimación
      shape = method
    )
  ) +
  
  geom_point(
    size = 3,
    alpha = 0.9
  ) +
  
  # facetas por sexo
  facet_wrap(~ sex) +
  
  labs(
    title = "Inferential Tension Map — Scenario S3 (Heaping)",
    x = "Absolute Bias",
    y = "Inferential Uncertainty (IQR)",
    color = "Method",
    shape = "Method"
  ) +
  
  theme_bw(base_size = 14) +
  
  theme(
    
    plot.title = element_text(hjust = 0.5),
    
    panel.grid.minor = element_blank(),
    
    legend.position = "bottom",
    
    legend.justification = "center"
    
  )

# ------------------------------------------------------------
# Mostrar gráfico
# ------------------------------------------------------------

print(plot_tension_S3)



# ============================================================
# Inferential Tension Map (publicable) — Escenario S3
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)

# ------------------------------------------------------------
# Preparar datos en formato largo
# ------------------------------------------------------------

map_S3 <- tab_S3 %>%
  
  select(
    sex,
    w_id,
    abs_bias_ddm,
    abs_bias_mcmc,
    ddm_IQR,
    c_IQR
  ) %>%
  
  pivot_longer(
    cols = c(abs_bias_ddm, abs_bias_mcmc),
    names_to = "method",
    values_to = "abs_bias"
  ) %>%
  
  mutate(
    
    method = case_when(
      method == "abs_bias_ddm" ~ "DDM",
      method == "abs_bias_mcmc" ~ "MCMC"
    ),
    
    IQR = ifelse(method == "DDM", ddm_IQR, c_IQR)
    
  )

# ------------------------------------------------------------
# Líneas de referencia (medias globales)
# ------------------------------------------------------------

bias_ref <- mean(map_S3$abs_bias)
iqr_ref  <- mean(map_S3$IQR)

# ------------------------------------------------------------
# Construcción del gráfico
# ------------------------------------------------------------

plot_tension_S3 <- map_S3 %>%
  
  ggplot(
    aes(
      x = abs_bias,
      y = IQR,
      color = method,
      shape = method
    )
  ) +
  
  # puntos
  geom_point(
    size = 3,
    alpha = 0.9
  ) +
  
  # líneas de referencia (fronteras de dominancia)
  geom_vline(
    xintercept = bias_ref,
    linetype = "dashed",
    color = "grey40"
  ) +
  
  geom_hline(
    yintercept = iqr_ref,
    linetype = "dashed",
    color = "grey40"
  ) +
  
  # facetas por sexo
  facet_wrap(~ sex) +
  
  labs(
    title = "Inferential Tension Map — Scenario S3 (Heaping)",
    subtitle = "Bias vs Inferential Uncertainty",
    x = "Absolute Bias",
    y = "Uncertainty (IQR)",
    color = "Method",
    shape = "Method"
  ) +
  
  theme_bw(base_size = 14) +
  
  theme(
    
    plot.title = element_text(hjust = 0.5),
    
    plot.subtitle = element_text(hjust = 0.5),
    
    panel.grid.minor = element_blank(),
    
    legend.position = "bottom",
    
    legend.justification = "center"
    
  )

# ------------------------------------------------------------
# Mostrar gráfico
# ------------------------------------------------------------

print(plot_tension_S3)


# ============================================================
# Parte 48.9.1 — Preparar insumos MCMC (S4)
# ------------------------------------------------------------
# OBJETIVO:
# - Construir mcmc_df_S4 a partir de ddm_results_S4
# - Crear stan_data_S4 en formato largo para Stan
# - Mantener exactamente el mismo pipeline usado en S2 y S3
# ============================================================

# ------------------------------------------------------------
# (1) CHECK mínimo: dataset S4 debe existir
# ------------------------------------------------------------
stopifnot(exists("ddm_results_S4"))
stopifnot(is.data.frame(ddm_results_S4))


# ------------------------------------------------------------
# (2) Fijar método base para MCMC
# ------------------------------------------------------------
mcmc_method <- "GGB"


# ------------------------------------------------------------
# (3) Filtrar columnas relevantes y tipar correctamente
# ------------------------------------------------------------
mcmc_df_S4 <- ddm_results_S4 |>
  dplyr::filter(method == mcmc_method) |>
  dplyr::select(replicate_id, sex, w_id, c_hat, c_true) |>
  dplyr::mutate(
    sex = as.character(sex),
    w_id = as.integer(w_id),
    replicate_id = as.integer(replicate_id),
    c_hat = as.numeric(c_hat),
    c_true = as.numeric(c_true)
  )


# ------------------------------------------------------------
# (4) Verificar rango de c_hat
# ------------------------------------------------------------
stopifnot(all(is.finite(mcmc_df_S4$c_hat)))
stopifnot(all(mcmc_df_S4$c_hat >= 0 & mcmc_df_S4$c_hat <= 1))


# ------------------------------------------------------------
# (5) Recorte suave para modelo Beta (evitar 0 y 1)
# ------------------------------------------------------------
eps <- 1e-3

mcmc_df_S4 <- mcmc_df_S4 |>
  dplyr::mutate(
    c_hat_beta = pmin(1 - eps, pmax(eps, c_hat))
  )


# ------------------------------------------------------------
# (6) Construir niveles de sexo y ventana
# ------------------------------------------------------------
sex_levels_S4 <- sort(unique(mcmc_df_S4$sex))
win_levels_S4 <- sort(unique(mcmc_df_S4$w_id))


# ------------------------------------------------------------
# (7) Mapear a índices enteros para Stan
# ------------------------------------------------------------
mcmc_df_S4 <- mcmc_df_S4 |>
  dplyr::mutate(
    sex_id = match(sex, sex_levels_S4),
    win_id = match(w_id, win_levels_S4)
  )


# ------------------------------------------------------------
# (8) Construir lista final para Stan
# ------------------------------------------------------------
stan_data_S4 <- list(
  N = nrow(mcmc_df_S4),
  S = length(sex_levels_S4),
  W = length(win_levels_S4),
  sex = mcmc_df_S4$sex_id,
  win = mcmc_df_S4$win_id,
  y = mcmc_df_S4$c_hat_beta
)


# ------------------------------------------------------------
# (9) CHECK final de consistencia
# ------------------------------------------------------------
stopifnot(
  stan_data_S4$N > 0,
  length(stan_data_S4$sex) == stan_data_S4$N,
  length(stan_data_S4$win) == stan_data_S4$N,
  length(stan_data_S4$y) == stan_data_S4$N,
  all(stan_data_S4$y > 0 & stan_data_S4$y < 1)
)


# ------------------------------------------------------------
# (10) Diagnóstico rápido (muy útil antes de Stan)
# ------------------------------------------------------------
print(range(stan_data_S4$y))
print(mean(stan_data_S4$y >= 0.999))


print("Parte 48.9.1 OK — stan_data_S4 listo.")


range(mcmc_df_S4$c_hat)
mean(mcmc_df_S4$c_hat == 1)
# ============================================================
# Parte 48.9.2 — Ejecutar Stan (S4)
# ------------------------------------------------------------
# OBJETIVO:
# - Guardar datos de S4
# - Convertirlos a JSON
# - Ejecutar Stan directamente desde el ejecutable
# ============================================================

library(jsonlite)

# ------------------------------------------------------------
# Rutas
# ------------------------------------------------------------

exe <- normalizePath("stan_models/c_latent_beta_logit")

data_rds  <- path.expand("~/stan_tmp/stan_data_S4.rds")
data_json <- path.expand("~/stan_tmp/stan_data_S4.json")
out_csv   <- path.expand("~/stan_tmp/s4_draws")

# ------------------------------------------------------------
# Guardar datos
# ------------------------------------------------------------

saveRDS(stan_data_S4, data_rds)

# ------------------------------------------------------------
# Convertir a JSON para Stan
# ------------------------------------------------------------

stan_data_S4 <- readRDS(data_rds)

jsonlite::write_json(
  stan_data_S4,
  data_json,
  auto_unbox = TRUE
)

# ------------------------------------------------------------
# Ejecutar Stan
# ------------------------------------------------------------

cmd <- sprintf(
  '"%s" sample num_warmup=500 num_samples=500 data file="%s" output file="%s.csv" random seed=48071',
  exe, data_json, out_csv
)

system(cmd)

# ============================================================
# Parte 48.9.3 — Construir c_mcmc_S4 desde draws de Stan
# ============================================================

library(dplyr)
library(tidyr)
library(readr)

# ------------------------------------------------------------
# Leer draws de Stan
# ------------------------------------------------------------

draws_df <- read_csv("~/stan_tmp/s4_draws.csv", comment = "#")

# ------------------------------------------------------------
# Seleccionar parámetros c_latent
# ------------------------------------------------------------

c_cols <- grep("^c_latent\\.", names(draws_df), value = TRUE)

# ------------------------------------------------------------
# Convertir a formato largo y resumir posterior
# ------------------------------------------------------------

c_mcmc_S4 <- draws_df |>
  select(all_of(c_cols)) |>
  pivot_longer(
    everything(),
    names_to = "param",
    values_to = "value"
  ) |>
  mutate(
    sex_id = as.integer(sub("c_latent\\.(\\d+)\\.(\\d+)", "\\1", param)),
    win_id = as.integer(sub("c_latent\\.(\\d+)\\.(\\d+)", "\\2", param))
  ) |>
  group_by(sex_id, win_id) |>
  summarise(
    c_median = median(value),
    c_IQR = IQR(value),
    .groups = "drop"
  )

# ------------------------------------------------------------
# Guardar resultado
# ------------------------------------------------------------

saveRDS(c_mcmc_S4, "~/stan_tmp/c_mcmc_S4_raw.rds")

print(head(c_mcmc_S4))



# ============================================================
# Parte 48.9.4 — Construir tabla comparativa S4
# DDM vs MCMC
# ============================================================

library(dplyr)

# ------------------------------------------------------------
# 1. Resumen DDM
# ------------------------------------------------------------

ddm_S4 <- mcmc_df_S4 |>
  group_by(sex, w_id) |>
  summarise(
    ddm_median = median(c_hat),
    ddm_IQR = IQR(c_hat),
    c_true = median(c_true),
    .groups = "drop"
  )

# ------------------------------------------------------------
# 2. Preparar resultados MCMC
# ------------------------------------------------------------

sex_levels_S4 <- sort(unique(mcmc_df_S4$sex))

c_mcmc_S4 <- c_mcmc_S4 |>
  mutate(
    sex = sex_levels_S4[sex_id],
    w_id = win_id
  ) |>
  select(sex, w_id, c_median, c_IQR)

# ------------------------------------------------------------
# 3. Combinar DDM y MCMC
# ------------------------------------------------------------

tab_S4 <- ddm_S4 |>
  left_join(c_mcmc_S4, by = c("sex", "w_id")) |>
  mutate(
    abs_bias_ddm = abs(ddm_median - c_true),
    abs_bias_mcmc = abs(c_median - c_true),
    delta_bias = abs_bias_ddm - abs_bias_mcmc
  )

# ------------------------------------------------------------
# 4. Revisar tabla
# ------------------------------------------------------------

print(utils::head(tab_S4, 10))



# ============================================================
# Parte 48.9.5 — Gráfico comparativo S4
# DDM vs MCMC
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)

# ------------------------------------------------------------
# 1. Preparar datos para gráfico
# ------------------------------------------------------------

plot_S4 <- tab_S4 |>
  select(sex, w_id,
         ddm_median,
         c_median,
         c_true) |>
  pivot_longer(
    cols = c(ddm_median, c_median),
    names_to = "method",
    values_to = "estimate"
  ) |>
  mutate(
    method = recode(method,
                    ddm_median = "DDM",
                    c_median = "MCMC")
  )

# ------------------------------------------------------------
# 2. Construir gráfico
# ------------------------------------------------------------

plot_S4 <- ggplot(plot_S4,
                  aes(x = w_id,
                      y = estimate,
                      color = method,
                      shape = method)) +
  
  geom_line(linewidth = 0.9)+
  geom_point(size = 2.5) +
  
  geom_hline(aes(yintercept = c_true),
             linetype = "dashed",
             color = "black") +
  
  facet_wrap(~sex) +
  
  labs(
    title = "Escenario S4 — Comparación DDM vs MCMC",
    x = "Ventana",
    y = "Estimación de completitud (c)",
    color = "Método",
    shape = "Método"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white"),
    legend.position = "bottom",
    legend.justification = "center"
  )

print(plot_S4)


# ============================================================
# Parte 49.1 — Base para mapa de tensión inferencial
# ============================================================

library(dplyr)

# ------------------------------------------------------------
# 1. Agregar etiqueta de escenario
# ------------------------------------------------------------

tab_S2$scenario <- "S2"
tab_S3$scenario <- "S3"
tab_S4$scenario <- "S4"

# ------------------------------------------------------------
# 2. Unir escenarios
# ------------------------------------------------------------

tension_df <- bind_rows(
  tab_S2,
  tab_S3,
  tab_S4
)

# ------------------------------------------------------------
# 3. Variable de tensión inferencial
# ------------------------------------------------------------

tension_df <- tension_df |>
  mutate(
    tension = abs_bias_ddm - abs_bias_mcmc
  )

# ------------------------------------------------------------
# 4. Revisar base
# ------------------------------------------------------------

print(head(tension_df, 10))


# ============================================================
# Normalizar nombres de columnas MCMC
# ============================================================

tab_S2 <- tab_S2 |>
  rename(
    c_median = mcmc_median,
    c_IQR = mcmc_IQR
  )

tab_S3 <- tab_S3 |>
  rename(
    c_median = c_median,
    c_IQR = c_IQR
  )



tension_df <- bind_rows(
  tab_S2 |> mutate(scenario = "S2"),
  tab_S3 |> mutate(scenario = "S3"),
  tab_S4 |> mutate(scenario = "S4")
) |>
  mutate(
    tension = abs_bias_ddm - abs_bias_mcmc
  )


head(tension_df,10)
# ============================================================
# Parte 49.2 — Heatmap de tensión inferencial
# ============================================================

# ============================================================
# Heatmap — Mapa de tensión inferencial
# ============================================================

library(ggplot2)
library(dplyr)

plot_tension <- ggplot(
  tension_df,
  aes(
    x = w_id,
    y = scenario,
    fill = tension
  )
) +
  
  # ----------------------------------------------------------
# Celdas del heatmap
# ----------------------------------------------------------
geom_tile(color = "white", linewidth = 0.3) +
  
  # ----------------------------------------------------------
# Separar por sexo
# ----------------------------------------------------------
facet_wrap(~sex) +
  
  # ----------------------------------------------------------
# Escala de colores
# ----------------------------------------------------------
scale_fill_gradient2(
  low = "#b2182b",
  mid = "white",
  high = "#2166ac",
  midpoint = 0,
  name = expression(Delta),
  guide = guide_colorbar(
    barwidth = 14,
    barheight = 0.6
  )
) +
  
  # ----------------------------------------------------------
# Etiquetas
# ----------------------------------------------------------
labs(
  title = "Mapa de tensión inferencial: DDM vs MCMC",
  subtitle = "Valores positivos indican mejora del modelo bayesiano",
  x = "Ventana",
  y = "Escenario"
) +
  
  # ----------------------------------------------------------
# Tema
# ----------------------------------------------------------
theme_minimal(base_size = 13) +
  
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white"),
    
    # Leyenda abajo centrada
    legend.position = "bottom",
    legend.justification = "center",
    
    # espacio entre gráfico y leyenda
    legend.box.margin = margin(t = 10),
    
    # tamaño texto leyenda
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10)
  )

# ------------------------------------------------------------
# Mostrar gráfico
# ------------------------------------------------------------
print(plot_tension)


# ============================================================
# Parte 50.1 — Error medio por escenario
# ============================================================

library(dplyr)

# ------------------------------------------------------------
# Promedio de sesgo absoluto por escenario
# ------------------------------------------------------------

summary_error <- tension_df |>
  group_by(scenario) |>
  summarise(
    mean_bias_ddm  = mean(abs_bias_ddm),
    mean_bias_mcmc = mean(abs_bias_mcmc),
    .groups = "drop"
  )

print(summary_error)


# ============================================================
# Parte 50.2 — Formato largo para ggplot
# ============================================================

library(tidyr)

summary_long <- summary_error |>
  pivot_longer(
    cols = starts_with("mean_bias"),
    names_to = "method",
    values_to = "bias"
  ) |>
  mutate(
    method = recode(
      method,
      mean_bias_ddm  = "DDM",
      mean_bias_mcmc = "MCMC"
    )
  )

print(summary_long)


# ============================================================
# Parte 50.3 — Frontera de mejora inferencial
# ============================================================

library(ggplot2)

plot_frontier <- ggplot(
  summary_long,
  aes(
    x = scenario,
    y = bias,
    color = method,
    group = method
  )
) +
  
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  
  scale_color_manual(
    values = c(
      "DDM" = "#b2182b",
      "MCMC" = "#2166ac"
    )
  ) +
  
  labs(
    title = "Frontera de mejora inferencial",
    subtitle = "Comparación del sesgo medio por escenario",
    x = "Escenario",
    y = "Sesgo absoluto medio",
    color = "Método"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print(plot_frontier)



# ============================================================
# Parte 51.1 — Resumen de desempeño MCMC
# ============================================================

library(dplyr)

summary_mcmc <- tension_df |>
  group_by(scenario) |>
  summarise(
    bias_mcmc = mean(abs_bias_mcmc),
    iqr_mcmc  = mean(c_IQR),
    .groups = "drop"
  )

print(summary_mcmc)

ls(pattern = "abi|ABI|ga|GA|hard")


# ============================================================
# Parte 51.2 — Consolidar resultados ABI
# ============================================================

library(dplyr)

abi_df <- bind_rows(
  df_S1_abi |> mutate(scenario = "S1"),
  df_S2_abi |> mutate(scenario = "S2"),
  df_S3_abi |> mutate(scenario = "S3"),
  df_S4_abi |> mutate(scenario = "S4")
)

print(head(abi_df))



# ============================================================
# Parte 51.3 — Resumen ABI por escenario (CORREGIDO)
# ============================================================

summary_abi <- abi_df |>
  group_by(scenario) |>
  summarise(
    bias_abi = mean(abs_bias),
    .groups = "drop"
  )

print(summary_abi)

summary_mcmc



# ============================================================
# Parte 51.4 — Comparación MCMC vs ABI
# ============================================================

compare_methods <- summary_mcmc |>
  left_join(summary_abi, by = "scenario")

print(compare_methods)
# ============================================================
#Parte 51.5 — Preparar datos para gráfico
library(tidyr)
# ============================================================

plot_df <- compare_methods |>
  select(scenario, bias_mcmc, bias_abi) |>
  pivot_longer(
    cols = -scenario,
    names_to = "method",
    values_to = "bias"
  ) |>
  mutate(
    method = recode(
      method,
      bias_mcmc = "MCMC",
      bias_abi  = "ABI"
    )
  )

print(plot_df)

# ============================================================
# Parte 51.6 — Gráfico MCMC vs ABI
# ============================================================

library(ggplot2)

plot_compare <- ggplot(
  plot_df,
  aes(
    x = scenario,
    y = bias,
    color = method,
    group = method
  )
) +
  
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  
  scale_color_manual(
    values = c(
      "MCMC" = "#2166ac",
      "ABI"  = "#1a9850"
    )
  ) +
  
  labs(
    title = "Comparación de desempeño inferencial",
    subtitle = "Sesgo absoluto medio por escenario",
    x = "Escenario",
    y = "Sesgo absoluto",
    color = "Método"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "bottom",
    legend.justification = "center"
  )

print(plot_compare)

# ============================================================
# Brecha absoluta de mejora
# ============================================================

compare_methods <- compare_methods |>
  mutate(
    delta_abi = bias_mcmc - bias_abi
  )

print(compare_methods)


compare_methods <- compare_methods |>
  mutate(
    improvement_pct =
      100 * (bias_mcmc - bias_abi) / bias_mcmc
  )

print(compare_methods)


compare_methods <- compare_methods |>
  mutate(
    robustness_index = bias_abi / bias_mcmc
  )

print(compare_methods)


# ============================================================
# Parte 52.1 — Ganancia inferencial de ABI
# ============================================================

compare_methods <- compare_methods |>
  mutate(
    gain_pct = 100 * (bias_mcmc - bias_abi) / bias_mcmc
  )

print(compare_methods)


# ============================================================
# Parte 52.2 — Mapa de ganancia inferencial
# ============================================================

library(ggplot2)

plot_gain <- ggplot(
  compare_methods,
  aes(
    x = scenario,
    y = gain_pct
  )
) +
  
  geom_col(
    fill = "#1a9850",
    width = 0.6
  ) +
  
  geom_text(
    aes(label = paste0(round(gain_pct,1), "%")),
    vjust = -0.4,
    size = 4
  ) +
  
  labs(
    title = "Ganancia inferencial del módulo ABI",
    subtitle = "Mejora porcentual respecto al estimador MCMC",
    x = "Escenario",
    y = "Ganancia (%)"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  )

print(plot_gain)


# ============================================================
# Gráfico tipo cascada de mejora inferencial
# ============================================================

library(ggplot2)

plot_gain2 <- ggplot(
  compare_methods,
  aes(
    x = scenario,
    y = bias_mcmc
  )
) +
  
  geom_segment(
    aes(
      xend = scenario,
      yend = bias_abi
    ),
    color = "#1a9850",
    linewidth = 1.5
  ) +
  
  geom_point(
    aes(y = bias_mcmc),
    size = 1.5,
    color = "#2166ac"
  ) +
  
  geom_point(
    aes(y = bias_abi),
    size = 1.5,
    color = "#1a9850"
  ) +
  
  geom_text(
    aes(
      y = (bias_mcmc + bias_abi)/2,
      label = paste0(round(gain_pct,1), "%")
    ),
    size = 4,
    vjust = -0.5
  ) +
  
  labs(
    title = "Reducción del sesgo mediante optimización bioinspirada",
    subtitle = "La longitud del segmento representa la mejora de ABI sobre MCMC",
    x = "Escenario",
    y = "Sesgo absoluto"
  ) +
  
  theme_minimal(base_size = 10) +
  
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "white"),
    panel.background = element_rect(fill = "white")
  )

print(plot_gain2)


ggplot(compare_methods,
       aes(x = bias_mcmc, y = bias_abi)) +
  
  geom_point(size = 4, color = "#1a9850") +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray40"
  ) +
  
  geom_text(
    aes(label = scenario),
    nudge_y = -0.002
  ) +
  
  labs(
    title = "Frontera de eficiencia inferencial",
    subtitle = "Puntos bajo la diagonal indican mejora del ABI",
    x = "Sesgo MCMC",
    y = "Sesgo ABI"
  ) +
  
  theme_minimal(base_size = 13)


# ============================================================
# Intentar cargar ggalt (si existe), si no continuar sin él
# ============================================================

if (requireNamespace("ggalt", quietly = TRUE)) {
  library(ggalt)
  message("ggalt cargado correctamente.")
} else {
  message("ggalt no disponible para esta versión de R. Usaremos ggplot2.")
}


# ============================================================
# Lollipop plot — Ganancia inferencial ABI
# ============================================================

library(ggplot2)

plot_gain_lollipop <- ggplot(
  compare_methods,
  aes(
    x = scenario,
    y = gain_pct
  )
) +
  
  # Línea del lollipop
  geom_segment(
    aes(
      x = scenario,
      xend = scenario,
      y = 0,
      yend = gain_pct
    ),
    color = "#1a9850",
    linewidth = 1.6
  ) +
  
  # Punto superior
  geom_point(
    size = 5,
    color = "#1a9850"
  ) +
  
  # Etiqueta porcentaje
  geom_text(
    aes(label = paste0(round(gain_pct,1), "%")),
    vjust = -0.6,
    size = 3.0
  ) +
  
  labs(
    title = "Ganancia inferencial del módulo ABI",
    subtitle = "Reducción porcentual del sesgo respecto al estimador MCMC",
    x = "Escenario",
    y = "Ganancia (%)"
  ) +
  
  theme_minimal(base_size = 10) +
  
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  )

print(plot_gain_lollipop)



# ============================================================
# Plano de eficiencia inferencial
# ============================================================

library(ggplot2)

plot_frontier <- ggplot(
  compare_methods,
  aes(
    x = bias_mcmc,
    y = bias_abi
  )
) +
  
  # diagonal de igualdad
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray40",
    linewidth = 1
  ) +
  
  geom_point(
    size = 4,
    color = "#1a9850"
  ) +
  
  geom_text(
    aes(label = scenario),
    nudge_y = -0.002,
    size = 4
  ) +
  
  labs(
    title = "Frontera de eficiencia inferencial",
    subtitle = "ABI domina cuando los puntos quedan bajo la diagonal",
    x = "Sesgo absoluto (MCMC)",
    y = "Sesgo absoluto (ABI)"
  ) +
  
  # límites visualmente más equilibrados
  xlim(0.12, 0.14) +
  ylim(0, 0.07) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  )

print(plot_frontier)



# ============================================================
# Trayectoria de refinamiento inferencial — versión final
# ============================================================

plot_refinement <- ggplot(compare_methods) +
  
  # flechas de mejora
  geom_segment(
    aes(
      x = bias_mcmc,
      y = bias_mcmc,
      xend = bias_mcmc,
      yend = bias_abi
    ),
    arrow = arrow(length = unit(0.18, "cm")),
    color = "#2c7fb8",
    linewidth = 1
  ) +
  
  # punto MCMC
  geom_point(
    aes(x = bias_mcmc, y = bias_mcmc, color = "MCMC"),
    size = 3.5
  ) +
  
  # punto ABI
  geom_point(
    aes(x = bias_mcmc, y = bias_abi, color = "ABI"),
    size = 3.5
  ) +
  
  # etiquetas escenarios
  geom_text(
    aes(
      x = bias_mcmc,
      y = bias_abi,
      label = scenario
    ),
    nudge_y = -0.003,
    size = 4
  ) +
  
  labs(
    title = "Trayectoria de refinamiento inferencial",
    subtitle = "Reducción del sesgo desde el estimador MCMC hacia el módulo ABI",
    x = "Sesgo absoluto (MCMC)",
    y = "Sesgo absoluto",
    color = "Estimador"
  ) +
  
  scale_color_manual(
    values = c(
      "MCMC" = "#d7301f",
      "ABI"  = "#1a9850"
    )
  ) +
  
  xlim(0.12, 0.14) +
  ylim(0, 0.14) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background  = element_rect(fill = "white"),
    legend.position  = "bottom"
  )

print(plot_refinement)



# ============================================================
# Preparar datos para gráfico comparativo
# ============================================================

compare_methods <- compare_methods |>
  dplyr::mutate(
    improvement = bias_mcmc - bias_abi,
    better = ifelse(bias_abi < bias_mcmc, "ABI mejora", "MCMC mejora")
  )


# ============================================================
# Gráfico comparativo con diferencia explícita
# ============================================================

library(ggplot2)

plot_compare <- ggplot(compare_methods, aes(x = scenario)) +
  
  # línea de diferencia
  geom_segment(
    aes(
      x = scenario,
      xend = scenario,
      y = bias_mcmc,
      yend = bias_abi
    ),
    color = "#2c7fb8",
    linewidth = 1
  ) +
  
  # punto MCMC
  geom_point(
    aes(y = bias_mcmc),
    color = "#d7301f",
    size = 4
  ) +
  
  # punto ABI
  geom_point(
    aes(y = bias_abi),
    color = "#1a9850",
    size = 4
  ) +
  
  # valor MCMC
  geom_text(
    aes(
      y = bias_mcmc,
      label = sprintf("%.3f", bias_mcmc)
    ),
    nudge_y = 0.006,
    color = "#d7301f",
    size = 4
  ) +
  
  # valor ABI
  geom_text(
    aes(
      y = bias_abi,
      label = sprintf("%.3f", bias_abi)
    ),
    nudge_y = -0.006,
    color = "#1a9850",
    size = 4
  ) +
  
  # diferencia
  geom_text(
    aes(
      y = (bias_mcmc + bias_abi)/2,
      label = paste0("Δ = ", sprintf("%.3f", bias_mcmc - bias_abi))
    ),
    fontface = "bold",
    size = 4
  ) +
  
  labs(
    title = "Comparación de desempeño inferencial",
    subtitle = "Reducción del sesgo absoluto entre MCMC y ABI",
    x = "Escenario",
    y = "Sesgo absoluto"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  )

print(plot_compare)



names(compare_methods)

summary_ddm <- tension_df |>
  dplyr::group_by(scenario) |>
  dplyr::summarise(
    bias_ddm = mean(abs_bias_ddm),
    .groups = "drop"
  )

print(summary_ddm)
#===============================================================================
# Paso 2 — agregar DDM a compare_methods
#===============================================================================

compare_methods <- compare_methods |>
  dplyr::left_join(summary_ddm, by = "scenario")

print(compare_methods)


#===============================================================================
#Paso 3 — construir trajectory_df
#===============================================================================

trajectory_df <- compare_methods |>
  dplyr::select(
    scenario,
    bias_ddm,
    bias_mcmc,
    bias_abi
  ) |>
  tidyr::pivot_longer(
    cols = c(bias_ddm, bias_mcmc, bias_abi),
    names_to = "method",
    values_to = "bias"
  ) |>
  dplyr::mutate(
    method = dplyr::recode(
      method,
      bias_ddm  = "DDM",
      bias_mcmc = "MCMC",
      bias_abi  = "ABI"
    ),
    method = factor(
      method,
      levels = c("DDM", "MCMC", "ABI")
    )
  )

print(trajectory_df)


# ============================================================
# Gráfico: trayectoria de reducción del error
# ============================================================

plot_error_trajectory <- ggplot(
  trajectory_df,
  aes(
    x = method,
    y = bias,
    group = scenario
  )
) +
  
  geom_line(
    color = "#8B2323",
    linewidth = 0.8
  ) +
  
  geom_point(
    color = "#53868B",
    size = 3.2
  ) +
  
  geom_text(
    aes(label = sprintf("%.3f", bias)),
    nudge_y = 0.004,
    size = 3.5
  ) +
  
  facet_wrap(~scenario) +
  
  labs(
    title = "Trayectoria del error inferencial",
    subtitle = "Arquitectura adaptativa: DDM → MCMC → ABI",
    x = "Estimador",
    y = "Sesgo absoluto"
  ) +
  
  theme_minimal(base_size = 10) +
  
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white"),
    strip.text = element_text(face = "bold")
  )

print(plot_error_trajectory)

