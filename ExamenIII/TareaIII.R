#Limpiar ambiente
rm(list = ls())
#-------------------------------------------------------------------------------

#Estudiante: Isaac Rodriguez Zuniga
#===============================================================================
#
#             18. CASINOS: TAMAÑO - GANANCIAS
#
#===============================================================================
#===============================================================================
#             Parte I: Ingreso de Datos
#===============================================================================
# Tamaño Casinos e Ingresos
tamano <- c(160, 227, 140, 144, 161, 147, 141)
ganancias <- c(189, 157, 140, 127, 123, 106, 101)
#Comprobando misma longitud 
(length(tamano)==length(ganancias))

#===============================================================================
#             Parte II: EDA Analisis Exploratorio de Datos
#===============================================================================
#Promedio
mean(tamano)
mean(ganancias)
#Desviacion Estandar
sd(tamano)
sd(ganancias)
#Coeficiente variacion
(sd(tamano)/mean(tamano) ) * 100
(sd(ganancias)/mean(ganancias)) * 100
#Resumen
summary(tamano)
summary(ganancias)

#===============================================================================
#             Parte III: Visualizacion Grafica Diagrama de Dispersion 
#===============================================================================
plot( tamano, ganancias,
      main = "Tamaño vs Ganancias de Casinos",
      xlab = "Tamaño (miles de pies)",
      ylab = "Ganancias (millones $)",
      pch = 19,                                   # Circulo Sólido
      col = "darkblue",
      cex = 1.5                                   # 50 % más grande
)
grid(col = "gray80", lty = "dotted")  # Cuadrícula

#===============================================================================
#             Parte IV: Correlacion
#===============================================================================
r <- cor(tamano,ganancias)
cat(paste("Coeficiente de correlacion es:\n",round(r,4)))
abs_r <- abs(r)

#Interpretacion
if(abs_r >= 0.90){
  cat("Correlacion MUY FUERTE ✅✅✅")
} else if (abs_r >= 0.70){
  cat("Correlacion FUERTE ✅")
} else if (abs_r >= 0.50){
  cat("Correlacion Moderada😟")
} else if (abs_r >= 0.30){
  cat("Correlacion debil😢")
} else {
  cat("Correlacion muy debil o nula❌")
}
  
#===============================================================================
#             Parte V: SIGNIFANCIA ESTADISTICA
#===============================================================================
signifancia_prueba <- cor.test(tamano,ganancias,conf.level = 0.95)
signifancia_prueba
#Extraer valores
valor_p <- signifancia_prueba$p.value
cat(paste("El valor de P:\n",round(valor_p,4)))
# Decisión
if (valor_p <= 0.05) {
  cat("✅ Correlación SIGNIFICATIVA (rechazamos H₀)\n")
} else {
  cat("❌ Correlación NO significativa (no rechazamos H₀)\n")
}

#===============================================================================
#             Parte VI: Regresión Lineal
#===============================================================================
modelo <- lm(ganancias ~ tamano)
modelo
summary(modelo)
#Extraer coeficientes a, b
a <- coef(modelo)[1]  #Intercepto
b <- coef(modelo)[2]  #Pendiente
cat("\nEcuación: Ŷ =", round(a, 2), "+", round(b, 2), "·X\n")
cat("Interpretación: Por cada 1000 pies² adicionales,\n")
cat("las ganancias aumentan $", round(b, 2), "millones\n")

#===============================================================================
#             Parte VII: Regresión Lineal
#===============================================================================
plot(tamano, ganancias,
     main = "Regresión: Tamaño vs Ganancias",
     xlab = "Tamaño (miles pies²)",
     ylab = "Ganancias (millones $)",
     pch = 19, col = "darkblue", cex = 1.5)

grid(col = "gray80", lty = "dotted")
# Añadir línea de regresión
abline(modelo, col = "red", lwd = 2)  # lwd = grosor
# Leyenda
legend("topright", 
       legend = c("Datos", "Regresión"),
       col = c("darkblue", "red"),
       pch = c(19, NA),      # NA = sin símbolo
       lty = c(NA, 1),       # NA = sin línea
       lwd = c(NA, 2))
# Añadir estadísticos al gráfico
text(135, 185, 
     paste0("r = ", round(r, 3), "\nP = ", round(valor_p, 4)),
     col = "darkred")
#===============================================================================
#             Parte VIII: Regresión Lineal
#===============================================================================
#Configurar panel 2x2
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))  # Márgenes más pequeños
plot(modelo)
par(mfrow = c(1, 1))  # Restaurar
# ¿Qué buscamos?
# 1. Residuals vs Fitted: Puntos aleatorios (sin patrón)
# 2. Q-Q Plot: Puntos sobre la línea (normalidad)
# 3. Scale-Location: Varianza constante
# 4. Residuals vs Leverage: Detectar valores influyentes  
#===============================================================================
#             Parte IX: Regresión Lineal
#===============================================================================
  
  



#==============================================================================
# VERIFICACIÓN COMPLETA - EJERCICIO 18
#==============================================================================

# Datos
tamano <- c(160, 227, 140, 144, 161, 147, 141)
ganancias <- c(189, 157, 140, 127, 123, 106, 101)

# 1. VERIFICAR CORRELACIÓN
r <- cor(tamano, ganancias)
cat("\n1. CORRELACIÓN:\n")
cat("   r =", round(r, 4), "\n")

if (abs(r) < 0.3) {
  cat("   → Muy débil (es NORMAL no ver patrón claro)\n")
} else if (abs(r) < 0.5) {
  cat("   → Débil (patrón tenue)\n")
} else if (abs(r) < 0.7) {
  cat("   → Moderada (patrón visible)\n")
} else {
  cat("   → Fuerte (patrón claro)\n")
}

# 2. VERIFICAR P-VALOR
prueba <- cor.test(tamano, ganancias)
p <- prueba$p.value
cat("\n2. SIGNIFICANCIA:\n")
cat("   P-valor =", round(p, 4), "\n")

if (p <= 0.05) {
  cat("   → SIGNIFICATIVA (rechazamos H₀)\n")
  cat("   → Conclusión: SÍ hay correlación lineal\n")
} else {
  cat("   → NO significativa (no rechazamos H₀)\n")
  cat("   → Conclusión: NO hay evidencia de correlación\n")
}

# 3. GRÁFICO SIMPLE
plot(tamano, ganancias,
     main = paste("r =", round(r, 3), ", P =", round(p, 3)),
     xlab = "Tamaño", ylab = "Ganancias",
     pch = 19, col = "darkblue", cex = 2)
grid()

# 4. GRÁFICOS DE DIAGNÓSTICO (con márgenes ajustados)
dev.new(width = 10, height = 8)  # Nueva ventana más grande
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))

modelo <- lm(ganancias ~ tamano)
plot(modelo)

par(mfrow = c(1, 1))
