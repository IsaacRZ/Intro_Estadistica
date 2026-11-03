#Limpiar ENV
rm(list = ls())
#Estudiante: Isaac Rodriguez Zuñiga
#==============================================================================
# EJERCICIO 18: Casino
#==============================================================================

# Datos
tamano <- c(160, 227, 140, 144, 161, 147, 141)
ganancias <- c(189, 157, 140, 127, 123, 106, 101)

# Análisis de correlación
prueba <- cor.test(tamano, ganancias)
r <- cor(tamano, ganancias)

# Modelo de regresión
modelo <- lm(ganancias ~ tamano)

# Reporte
cat("\n=== EJERCICIO 18: CASINOS ===\n\n")
cat("Correlación: r =", round(r, 3), "\n")
cat("P-valor:", round(prueba$p.value, 4), "\n\n")

if (prueba$p.value <= 0.05) {
  cat("✅ Conclusión: SÍ hay correlación lineal significativa\n")
} else {
  cat("❌ Conclusión: NO hay correlación lineal significativa\n")
  cat("   (P > 0.05, no rechazamos H₀)\n")
}

# Gráfico principal
plot(tamano, ganancias,
     main = sprintf("Casinos: r=%.3f, P=%.3f", r, prueba$p.value),
     xlab = "Tamaño (miles pies²)", ylab = "Ganancias (millones $)",
     pch = 19, col = "darkblue", cex = 2)
grid()
abline(modelo, col = "red", lwd = 2, lty = 2)  # Línea punteada

# Diagnóstico (ventana aparte)
windows(width = 10, height = 8)  # o dev.new() en Mac/Linux
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(modelo)
par(mfrow = c(1, 1))

cat("Conclusión: ❌ NO hay evidencia suficiente de correlación lineal significativa")
#==============================================================================
# EJERCICIO 19: Tarifas Aeras
#==============================================================================

# Datos
dias_30 <- c(244, 260, 264, 264, 278, 318, 280)
dia_1 <- c(456, 614, 567, 943, 628, 1088, 536)

# Análisis de correlación
prueba <- cor.test(dias_30, dia_1)
r <- cor(dias_30, dia_1)

# Modelo de regresión
modelo <- lm(dia_1 ~ dias_30)

# Reporte
cat("\n=== EJERCICIO 19: TARIFAS AÉREAS ===\n\n")
cat("Correlación: r =", round(r, 3), "\n")
cat("P-valor:", round(prueba$p.value, 4), "\n\n")

if (prueba$p.value <= 0.05) {
  cat("✅ Conclusión: SÍ hay correlación lineal significativa\n")
} else {
  cat("❌ Conclusión: NO hay correlación lineal significativa\n")
  cat("   (P > 0.05, no rechazamos H₀)\n")
}

# Gráfico principal
plot(dias_30, dia_1,
     main = sprintf("Tarifas: r=%.3f, P=%.3f", r, prueba$p.value),
     xlab = "Precio 30 días ($)", ylab = "Precio 1 día ($)",
     pch = 19, col = "steelblue", cex = 2)
grid()
abline(modelo, col = "red", lwd = 2, lty = 2)

# Diagnóstico
dev.new(width = 10, height = 8)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(modelo)
par(mfrow = c(1, 1))

cat("Conclusión: ❌ NO hay evidencia suficiente de correlación lineal significativa")

#==============================================================================
# EJERCICIO 20: PASAJEROS Y ESPACIOS DE ESTACIONAMIENTO
#==============================================================================

# Datos
pasajeros <- c(3453, 1350, 1126, 3120, 2641, 277, 579, 2532)
espacios <- c(1653, 676, 294, 950, 1216, 179, 466, 1454)

# Análisis de correlación
prueba <- cor.test(pasajeros, espacios)
r <- cor(pasajeros, espacios)

# Modelo de regresión
modelo <- lm(espacios ~ pasajeros)

# Reporte
cat("\n=== EJERCICIO 20: ESTACIONAMIENTOS ===\n\n")
cat("Correlación: r =", round(r, 3), "\n")
cat("P-valor:", round(prueba$p.value, 4), "\n\n")

if (prueba$p.value <= 0.05) {
  cat("✅ Conclusión: SÍ hay correlación lineal significativa\n")
} else {
  cat("❌ Conclusión: NO hay correlación lineal significativa\n")
  cat("   (P > 0.05, no rechazamos H₀)\n")
}

# Gráfico principal
plot(pasajeros, espacios,
     main = sprintf("Estacionamientos: r=%.3f, P=%.3f", r, prueba$p.value),
     xlab = "Número de pasajeros", ylab = "Espacios de estacionamiento",
     pch = 19, col = "forestgreen", cex = 2)
grid()
abline(modelo, col = "red", lwd = 2, lty = 2)

# Diagnóstico
dev.new(width = 10, height = 8)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(modelo)
par(mfrow = c(1, 1))

#==============================================================================
# EJERCICIO 21: COSTOS DE REPARACIÓN DE AUTOMÓVILES
#==============================================================================

# Datos
choques_frontales <- c(936, 978, 2252, 1032, 3911, 4312, 3469)
choques_traseros <- c(1480, 1202, 802, 3191, 1122, 739, 2767)

# Análisis de correlación
prueba <- cor.test(choques_frontales, choques_traseros)
r <- cor(choques_frontales, choques_traseros)

# Modelo de regresión
modelo <- lm(choques_traseros ~ choques_frontales)

# Reporte
cat("\n=== EJERCICIO 21: COSTOS DE REPARACIÓN ===\n\n")
cat("Correlación: r =", round(r, 3), "\n")
cat("P-valor:", round(prueba$p.value, 4), "\n\n")

if (prueba$p.value <= 0.05) {
  cat("✅ Conclusión: SÍ hay correlación lineal significativa\n")
} else {
  cat("❌ Conclusión: NO hay correlación lineal significativa\n")
  cat("   (P > 0.05, no rechazamos H₀)\n")
}

# Gráfico principal
plot(choques_frontales, choques_traseros,
     main = sprintf("Costos reparación: r=%.3f, P=%.3f", r, prueba$p.value),
     xlab = "Costo choque frontal ($)", ylab = "Costo choque trasero ($)",
     pch = 19, col = "orange", cex = 2)
grid()
abline(modelo, col = "red", lwd = 2, lty = 2)

# Diagnóstico
dev.new(width = 10, height = 8)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(modelo)
par(mfrow = c(1, 1))
