# 1: DEFINIR TUS DATOS

# 9 pronósticos de índice para Octubre 2025
pronosticos_oct_2025 <- c(
  161.4956,  # Alimentos, Bebidas y Tabaco
  134.9859,  # Mercancías no Alimenticias
  124.3311,  # Vivienda
  141.2674,  # Educación
  143.1139,  # Otros Servicios
  160.2103,  # Frutas y Verduras
  162.2297,  # Pecuarios
  123.8102,  # Energeticos
  132.5548   # Tarifas Autorizadas por el Gobierno
)

# 9 ponderadores (como decimales)
ponderadores <- c(
  0.1721,  # Alimentos, Bebidas y Tabaco
  0.2032,  # Mercancías no Alimenticias
  0.1805,  # Vivienda
  0.0252,  # Educación
  0.1863,  # Otros Servicios
  0.0478,  # Frutas y Verduras
  0.0588,  # Pecuarios
  0.0805,  # Energeticos
  0.0455   # Tarifas Autorizadas por el Gobierno
)

# Crear un data.frame base
df <- data.frame(
  Pronostico_Oct2025 = pronosticos_oct_2025,
  Ponderador_wi = ponderadores
)

# MÉTODO: AGREGAR TASAS (fórmula π_t = Σ(w_i * π_i,t))

print("--- MÉTODO 2: AGREGAR TASAS ---")

# 2.A: ¡¡¡ DATOS !!!
# 9 niveles del índice de SEPTIEMBRE 2025
niveles_sep_2025_componentes <- c(
  160.920,  # Alimentos, Bebidas y Tabaco 
  134.548,  # Mercancías no Alimenticias 
  124.001,  # Vivienda 
  140.908,  # Educación 
  142.457,  # Otros Servicios 
  159.180,  # Frutas y Verduras 
  161.899,  # Pecuarios 
  121.312,  # Energéticos 
  132.386   # Tarifas Autorizadas
)

# Añadir al data.frame
df$Nivel_Sep2025 <- niveles_sep_2025_componentes

# 2.B: Calcular la TASA de inflación mensual (π_i,t) para CADA componente
# π_i,t = (Nivel_Oct_i / Nivel_Sep_i) - 1
df$Tasa_Inflacion_Mensual_pi_t <- (df$Pronostico_Oct2025 / df$Nivel_Sep2025) - 1

# 2.C: Calcular la contribución de cada componente
# Contribución_i = w_i * π_i,t
df$Contribucion_wi_pit <- df$Ponderador_wi * df$Tasa_Inflacion_Mensual_pi_t

# 2.D: Calcular la inflación general sumando las contribuciones
# π_t = Σ (Contribución_i)
inflacion_mensual_M2_tasa <- sum(df$Contribucion_wi_pit)

# Convertir a porcentaje
inflacion_mensual_M2 <- inflacion_mensual_M2_tasa * 100
print(paste("Inflación Mensual Pronosticada (Método 2):", inflacion_mensual_M2, "%"))

# Opcional: Ver el data.frame completo con los cálculos del Método 2
print("Revisión de cálculos (Método 2):")
print(df)

# --- CÁLCULO DE INFLACIÓN MENSUAL SUBYACENTE Y NO SUBYACENTE ---
# (Continuación de tu script)

# 1. Definir los grupos (según el orden de tus datos)
# Subyacente = Mercancías (Alim y No Alim) + Servicios (Viv, Ed, Otros)
indices_subyacente <- 1:5
# No Subyacente = Agropecuarios (FyV, Pec) + Energéticos (Energ, Tarifas)
indices_no_subyacente <- 6:9

# 2. Calcular la contribución total de cada grupo
# (Esto suma la columna df$Contribucion_wi_pit para cada grupo)
contrib_total_sub <- sum(df$Contribucion_wi_pit[indices_subyacente])
contrib_total_no_sub <- sum(df$Contribucion_wi_pit[indices_no_subyacente])

# 3. Calcular el peso total de cada grupo
# (Esto suma la columna df$Ponderador_wi para cada grupo)
peso_total_sub <- sum(df$Ponderador_wi[indices_subyacente])
peso_total_no_sub <- sum(df$Ponderador_wi[indices_no_subyacente])

# 4. Calcular la inflación mensual de cada agregado (tasa ponderada)
# Fórmula: Suma(Contribuciones) / Suma(Pesos)
inflacion_mensual_subyacente_tasa <- contrib_total_sub / peso_total_sub
inflacion_mensual_no_subyacente_tasa <- contrib_total_no_sub / peso_total_no_sub

# --- Resultados Mensuales ---
print("--- RESULTADOS DE INFLACIÓN MENSUAL (Oct 2025) ---")
print(paste("Inflación Mensual General:", inflacion_mensual_M2, "%"))
print(paste("Inflación Mensual Subyacente:", inflacion_mensual_subyacente_tasa * 100, "%"))
print(paste("Inflación Mensual No Subyacente:", inflacion_mensual_no_subyacente_tasa * 100, "%"))

# --- CÁLCULO DE INFLACIÓN ANUAL (REQUIERE DATOS DE OCT 2024) ---

# 1. ¡¡¡ DATOS FALTANTES !!!
# Pega los 9 niveles del índice de OCTUBRE 2024 aquí
# (Deben estar en el MISMO orden que los otros vectores)
niveles_oct_2024_componentes <- c(
  150.0, # Alimentos (Reemplazar)
  130.0, # No Alimenticias (Reemplazar)
  120.0, # Vivienda (Reemplazar)
  135.0, # Educación (Reemplazar)
  138.0, # Otros Servicios (Reemplazar)
  155.0, # Frutas y Verduras (Reemplazar)
  160.0, # Pecuarios (Reemplazar)
  110.0, # Energeticos (Reemplazar)
  130.0  # Tarifas (Reemplazar)
)

# 2. Añadir al data.frame
df$Nivel_Oct2024 <- niveles_oct_2024_componentes

# 3. Calcular el "agregado" (Índice * Ponderador) para ambos años
# Agregados de Octubre 2025
df$Agregado_Oct2025 <- df$Ponderador_wi * df$Pronostico_Oct2025
# Agregados de Octubre 2024
df$Agregado_Oct2024 <- df$Ponderador_wi * df$Nivel_Oct2024

# 4. Calcular inflación anual para cada agregado
# Fórmula: (Suma(Agregados_Oct2025) / Suma(Agregados_Oct2024)) - 1

# General (todos los índices)
I_general_oct25 <- sum(df$Agregado_Oct2025)
I_general_oct24 <- sum(df$Agregado_Oct2024)
inflacion_anual_general <- ((I_general_oct25 / I_general_oct24) - 1) * 100

# Subyacente (índices 1:5)
I_sub_oct25 <- sum(df$Agregado_Oct2025[indices_subyacente])
I_sub_oct24 <- sum(df$Agregado_Oct2024[indices_subyacente])
inflacion_anual_subyacente <- ((I_sub_oct25 / I_sub_oct24) - 1) * 100

# No Subyacente (índices 6:9)
I_no_sub_oct25 <- sum(df$Agregado_Oct2025[indices_no_subyacente])
I_no_sub_oct24 <- sum(df$Agregado_Oct2024[indices_no_subyacente])
inflacion_anual_no_subyacente <- ((I_no_sub_oct25 / I_no_sub_oct24) - 1) * 100

# --- Resultados Anuales ---
print("--- RESULTADOS DE INFLACIÓN ANUAL (Oct 2025 vs Oct 2024) ---")
print(paste("Inflación Anual General:", inflacion_anual_general, "%"))
print(paste("Inflación Anual Subyacente:", inflacion_anual_subyacente, "%"))
print(paste("Inflación Anual No Subyacente:", inflacion_anual_no_subyacente, "%"))

