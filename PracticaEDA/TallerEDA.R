#WD
setwd("C:/Users/LENOVO/Documents/Big Data/Intro.Estadistica/")
#Limpieza ENV
rm(list = ls())

# Paquetes
install.packages("ggplot2") #Para graficos
install.packages("dplyr")   #Para manipular datos
install.packages("corrplot")#Para mapa de calor
install.packages("reshape2")#Para reestructurar datos

library(ggplot2)
library(dplyr)
library(corrplot)
library(reshape2)
      
#Mostrar numeros sin notacion cientifica
options(scipen=999)

#Cargar datos
datos <- read.csv("PracticaEDA/Calificaciones.csv")

#Resumen dataset
cat("El dataset tiene:",nrow(datos),"filas")
cat("El dataset tiene:",ncol(datos),"columnas")
head(datos)
tail(datos)
str(datos) #Estructura data frame: tipos variables
names(datos) #Nombre columnas-variables
summary(datos) #Resumen variables

colnames(datos) <- c(
  "ID", # Student_ID
  "Asistencia", # Attendance_Rate
  "Examen_Interno_2", # Internal_Test_1
  "Examen_Interno_2", # Internal_Test_2
  "Promedio_Tareas", # Assignment_Avg
  "Horas_Estudio", # Study_Hours_Per_Day
  "Nota_Final" # Final_Exam_Mark
)

#Valores faltantes NA
colSums(is.na(datos))

#Estadistica Descriptiva 
#variable: Nota_Final
#Medidas de Tendencia Central:
#    Media (x¯): Promedio de todos los valores
#    Mediana: Valor que divide los datos a la mitad
#    Moda: Valor que mas se repite
#Medidas de Disperision:
#    Varianza (s2): Indica que tan dispersos estan los datos
#    Desviacion Estandar (s): Raiz cuadrada de la varianza
#    Cuartiles: Dividen los datos en 4 partes iguales

#Medidas tendencia central
media <- mean(datos$Nota_Final)
cat("La media es:",round(media,3),"\n")    

mediana <- median(datos$Nota_Final)
cat("La mediana es:",round(mediana,3),"\n")    

tabla_freq <- table(round(datos$Nota_Final,0))
moda <- as.numeric(names(tabla_freq)[which.max(tabla_freq)])
cat("La moda es:",round(moda,3),"\n")    

#Medidas de disperision
varianza <- var(datos$Nota_Final)
cat("La varianza es:",round(varianza,3),"\n")    

desv_est <- sd(datos$Nota_Final)
cat("La desviacion estandar es:",round(desv_est,3),"\n")    

cuartiles <- quantile(datos$Nota_Final, probs = c(0.25, 0.50, 0.75))
cat("Q1 (25%):", round(cuartiles[1],2))
cat("Q2 (50%):", round(cuartiles[2],2))
cat("Q2 (75%):", round(cuartiles[3],2))

rango <- max(datos$Nota_Final) - min(datos$Nota_Final)
cat("El rango es:",round(rango,3),"\n")    

# Visualizacion datos
#Grafico Pastel Rendimiento -> Nota_Final
datos$Rendimiento <- cut(datos$Nota_Final,
                         breaks = c(0,60,70,80,90,100),
                         labels = c("Reprobado","Suficiente","Bueno",
                                    "Muy bueno","Excelente"),
                         include.lowest = TRUE
  
)
frequencias <- table(datos$Rendimiento)
porcentajes <- round(prop.table(frequencias) * 100, 1)

etiquetas <- paste(names(frequencias) , "\n", porcentajes , "%", sep = "")
colores <- c("#FF6B6B", "#FFA94D", "#FFD93D","#6BCB77", "#4D96FF")
pie(frequencias,
    labels = etiquetas,
    col = colores,
    main ="Distribucion rendimiento academico")

#Grafico de Barras Horizontales -> Nivel_Asistencia
datos$Nivel_Asistencia <- cut(datos$Asistencia,
                             breaks = c(0,60,75,90,100),
                             labels = c("Bajo","Regular","Bueno","Excelente"),
                             include.lowest = TRUE) 

freq_asistencia <- table(datos$Nivel_Asistencia)
barplot(freq_asistencia,
        horiz = TRUE,
        col=c("#FF6B6B","#FFA94D","#6BCB77","#4D96FF"),
        main = "Estudiantes por Nivel de Asistencia",
        xlab = "Numero de Estudiantes",
        ylab = "Nivel de Asistencia",
        las = 1)
#Diagrama de cajas: Examenes 1 y 2
#El diagrama de cajas (boxplot) muestra:
#   La mediana (l´ınea central de la caja)
#   Los cuartiles Q1 y Q3 (bordes de la caja)
#   Los valores m´ınimo y m´aximo (bigotes)
#   Los valores at´ıpicos (puntos fuera de los bigotes)

boxplot(datos$Examen_Interno_2, datos$Examen_Interno_2,
        names = c("Examen Interno 1","Examen Interno 2"),
        col = c("#4D96FF", "#6BCB77"),
        main = "Comparacion Examenes Internos",
        ylab = "Calificacion (0-100)",
        border = "darkblue")
abline(h = mean(datos$Examen_Interno_2, col = "red", lty = 2))

#EstadisticasdelExamenInterno
cat("===EXAMENINTERNO1===\n")
cat("Media:",round(mean(datos$Examen_Interno_2),2),"\n")
cat("Mediana:",round(median(datos$Examen_Interno_2),2),"\n")
cat("Desv.Est.:",round(sd(datos$Examen_Interno_2),2),"\n\n")
cat("===EXAMENINTERNO 2===\n")
cat("Media:",round(mean(datos$Examen_Interno_2),2),"\n")
cat("Mediana:",round(median(datos$Examen_Interno_2),2),"\n")
cat("Desv.Est.:",round(sd(datos$Examen_Interno_2),2),"\n\n")

#Grafico Violin Nota_Final * Nivel_Asistencia
#El gr´afico de viol´ın combina un boxplot con una estimaci´on de densidad. Muestra:
#   La forma de la distribuci´on (ancho del viol´ın)
#   La mediana y cuartiles (boxplot interior)
#   La densidad de los datos en diferentes valores
#Es ´util para comparar distribuciones entre grupos.

ggplot(datos,aes(x=Nivel_Asistencia,y=Nota_Final,
                 fill=Nivel_Asistencia))+
  geom_violin(trim=FALSE,alpha=0.7)+
  geom_boxplot(width=0.15,fill="white")+
  scale_fill_manual(values=c("#FF6B6B","#FFA94D",
                             "#6BCB77","#4D96FF"))+
  labs(
    title="DistribuciondeNotaFinalporNiveldeAsistencia",
    x="NiveldeAsistencia",
    y="NotadelExamenFinal"
  )+
  theme_minimal()+
  theme(legend.position="none")

#Analisis Normalidad: Nota Examen Final
#La distribuci´on normal tiene forma de campana sim´etrica. Muchas pruebas estad´ısticas
#(como la correlaci´on de Pearson) asumen que los datos son normales.
#¿C´omo se eval´ua la normalidad?
#   1. Histograma: Verificar si tiene forma de campana
#   2. Q-Q Plot: Los puntos deben seguir la l´ınea diagonal
#   3. Prueba de Shapiro-Wilk: Si p > 0.05, los datos son normales
#   4. Prueba de Kolmogorov-Smirnov: Si p > 0.05, los datos son normales

#Crearhistograma
hist(datos$Nota_Final,
     breaks=20,
     col="#4D96FF",
     border="white",
     main="Histograma de NotaFinal",
     xlab="Nota del ExamenFinal",
     ylab="Frecuencia",
     freq=FALSE) #Usar densidad en lugardefrecuencia

#Agregarcurvanormalteorica
curve(dnorm(x,mean=mean(datos$Nota_Final),sd=
              sd(datos$Nota_Final)),
      add=TRUE,
      col="red",
      lwd=2)

#Agregarleyenda
legend("topright",
       legend="CurvaNormal",
       col="red",
       lwd=2, )

#Crear grafico Q-Q
qqnorm(datos$Nota_Final,
       main="Grafico Q-Q: NotaFinal",
       xlab="Cuantiles Teoricos",
       ylab="Cuantiles de los Datos",
       col="#4D96FF",
       pch=19,
       cex=0.6)
#Agregarlineadereferencia
qqline(datos$Nota_Final,col="red",lwd=2)

# Prueba de Shapiro - Wilk
# NOTA : Esta prueba funciona mejor con menos de 5000 datos
shapiro_test<-shapiro.test(datos$Nota_Final)
cat("===PRUEBADESHAPIRO-WILK=== \n")
cat("Estadistico W:",round(shapiro_test$statistic,4),"\n")
cat("Valorp:",round(shapiro_test$p.value,5),"\n")
#Interpretarresultado
if(shapiro_test$p.value>0.05){
  cat("Conclusion: Los datos SON NORMALES(p>0.05)\n")
}else{
  cat("Conclusion: Los datos NO SON NORMALES(p<=0.05)\n")
}  

#PruebadeKolmogorov-Smirnov
#Primeroseestandarizanlosdatos
datos_std<-(datos$Nota_Final-mean(datos$Nota_Final))/sd(datos$Nota_Final)
ks_test<-ks.test(datos_std,"pnorm")

cat("===PRUEBADEKOLMOGOROV-SMIRNOV===\n")
cat("Estadistico D:",round(ks_test$statistic,4),"\n")
cat("Valorp:",ks_test$p.value,"\n")

#Interpretarresultado
if(ks_test$p.value>0.05){
  cat("Conclusion: Los datos SON NORMALES(p>0.05)\n")
}else{
  cat("Conclusion: Los datos NO SON NORMALES(p<=0.05)\n")
}  

# 10.1 Mapa de Calor (Heatmap) de Correlaciones
# Se seleccionan solo las variables numéricas.
vars_numericas <- datos[, c("Asistencia", "Examen_Interno_2", "Examen_Interno_2", "Promedio_Tareas", "Horas_Estudio", "Nota_Final")]
# 'cor()' calcula la matriz de correlación de Pearson (por defecto).
matriz_cor <- cor(vars_numericas)
round(matriz_cor, 2) # Muestra la matriz de coeficientes 'r' redondeada.
      
# 'corrplot()' visualiza la matriz con colores.
corrplot(matriz_cor,
         method = "color", # Usa colores para la magnitud.
         type = "upper", # Muestra solo la parte superior (la matriz es simétrica).
         addCoef.col = "black", # Muestra el valor del coeficiente.
         number.cex = 0.7,
         tl.col = "black",
         tl.srt = 45,
         col = colorRampPalette(c("#FF6B6B", "white", "#4D96FF"))(100), # Rango de color.
         title = "Mapa de Calor - Correlaciones",
         mar = c(0, 0, 2, 0)
)
# ✍ Espacio para Respuesta: Correlación más fuerte: Examen_Interno_1 y Examen_Interno_2 (r=0.97). Negativa: Sí (Horas_Estudio con Asistencia, r=-0.16). Más correlacionada con Nota Final: Examen_Interno_1 (r=0.88).

# 10.3 Gráfico de Dispersión y Cálculo de Correlación
# Muestra la relación visual entre 'Asistencia' y 'Nota_Final'.
correlacion <- cor(datos$Asistencia, datos$Nota_Final) # Coeficiente r
prueba_cor <- cor.test(datos$Asistencia, datos$Nota_Final) # Prueba de significancia (valor p)

# 'plot()' crea el gráfico. 'abline()' añade la línea de mejor ajuste (regresión lineal).
plot(datos$Asistencia, datos$Nota_Final,
     main = "Relación entre Asistencia y Nota Final",
     xlab = "Porcentaje de Asistencia",
     ylab = "Nota del Examen Final",
     col = "#4D96FF",
     pch = 19,
     cex = 0.7
)
abline(lm(Nota_Final ~ Asistencia, data = datos), col = "red", lwd = 2)
# ✍ Espacio para Respuesta: Coeficiente r = 0.5369. Valor p = 2.2e-16. Tipo: Moderada. ¿Significativa?: Sí.

# ------------------------------------------------------------------------------
# 11. REGRESIÓN LINEAL SIMPLE
# ------------------------------------------------------------------------------

# 11.1 Crear el Modelo de Regresión (Nota Final ~ Asistencia)
# 'lm()' (linear model) ajusta el modelo de regresión.
modelo <- lm(Nota_Final ~ Asistencia, data = datos)
resumen_modelo <- summary(modelo)
print(resumen_modelo)

# Extracción de coeficientes y R cuadrado para la respuesta.
intercepto <- coef(modelo)[1]
pendiente <- coef(modelo)[2]
r_cuadrado <- resumen_modelo$r.squared
# ✍ Espacio para Respuesta: Ecuación: Nota Final = 30.67 + 0.49 × Asistencia. R2 = 0.2882. Interpretación: La Asistencia explica el 28.82 % de la variabilidad en la nota final.

# 11.2 Realizar Predicciones
# Se crea un nuevo dataframe con el valor a predecir.
mi_prediccion <- data.frame(Asistencia = 85)
# 'predict()' utiliza el modelo ajustado para estimar la 'Nota_Final'.
resultado <- predict(modelo, newdata = mi_prediccion)
cat("Nota predicha para 85% de asistencia:", round(resultado, 1), "\n")
# ✍ Espacio para Respuesta: Si un estudiante tiene 85% de asistencia: Nota Final predicha = 72.3

# ------------------------------------------------------------------------------
# 12. ACTIVIDADES DE CIERRE
# ------------------------------------------------------------------------------

# ✍ Respuestas Finales (Resumen):
# 1. Promedio de Nota Final: 68.37
# 2. ¿Son normales los datos? Justificación: No, p ≤ 0.05 en pruebas de normalidad.
# 3. ¿Existe relación significativa? Justificación: Sí, correlación moderada (r=0.54) con p ≤ 0.05.
# 4. Aumento por punto de asistencia: 0.49 (es la pendiente del modelo de regresión).
# 5. Recomendaciones: Priorizar Exámenes Internos 1 (r=0.88 con Nota Final) y mantener alta asistencia (cada punto aumenta la nota en 0.49).

# ==============================================================================
# FIN DEL CÓDIGO
# ==============================================================================
