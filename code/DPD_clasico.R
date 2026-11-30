rm(list=ls(all=TRUE))
library(writexl)
#Generando estructuras de carpetas
# Eliminar la carpeta salidas y todo su contenido
if (dir.exists(file.path(".", "salidas"))) {
  unlink(file.path(".", "salidas"), recursive = TRUE)
}

# Crear nuevamente las carpetas
for (carpeta in c("graficos", "excel", "pdf", "html")) {
  dir.create(
    file.path(".", "salidas", carpeta),
    recursive = TRUE,
    showWarnings = FALSE
  )
}
dir.create(file.path(".","script"),showWarnings = FALSE, recursive=TRUE)
dir.create(file.path(".","rmd"),showWarnings = FALSE, recursive=TRUE)
dir.create(file.path(".","qmd"),showWarnings = FALSE, recursive=TRUE)
dir.create(file.path(".","BD"),showWarnings = FALSE, recursive=TRUE)

# Construcción del data.frame
rendimiento_avena <- c(
  # Vicland (1) - Bloques 1 al 4
  42.9, 53.8, 49.5, 44.4,
  41.6, 58.5, 53.8, 41.8,
  28.9, 43.9, 40.7, 28.3,
  30.8, 46.3, 39.4, 34.7,
  
  # Vicland (2) - Bloques 1 al 4
  53.3, 57.6, 59.8, 64.1,
  69.6, 69.6, 65.8, 57.4,
  45.4, 42.4, 41.4, 44.1,
  35.1, 51.9, 45.4, 51.6,
  
  # Clinton - Bloques 1 al 4
  62.3, 63.4, 64.5, 63.6,
  58.5, 50.4, 46.1, 56.1,
  44.6, 45.0, 62.6, 52.7,
  50.3, 46.7, 50.3, 51.8,
  
  # Branch - Bloques 1 al 4
  75.4, 70.3, 68.8, 71.6,
  65.6, 67.3, 65.3, 69.4,
  54.0, 57.6, 45.6, 56.6,
  52.7, 58.5, 51.0, 47.4
)

# Definición de los factores
factor_A <- rep(c("Vicland (1)", "Vicland (2)", "Clinton", "Branch"), each = 16)
bloques <- rep(rep(1:4, each = 4), times = 4)
factor_B <- rep(c("Control", "Ceresan M", "Panogen", "Agrox"), times = 16)

# Creación de la estructura final
datos_avena <- data.frame(
  Bloque = as.factor(bloques),
  Semilla = as.factor(factor_A),         # Parcela principal (Factor A)
  Tratamiento = as.factor(factor_B),     # Subparcela (Factor B)
  Rendimiento = rendimiento_avena        # Variable de respuesta
)

#####################################
# 1. ANÁLISIS GRÁFICO DE LOS DATOS  #
#####################################
source(file.path(".","code","funciones.R"))

#Aqui se presentan tres forma diferentes de obtener en una sola variable una combinación de los dos factores.
datos_avena$Interaccion <- with(datos_avena, interaction(Semilla, Tratamiento, sep = " - "))
datos_avena$Interaccion2 <- with(datos_avena, as.factor((paste(Semilla, Tratamiento, sep = " - "))))
datos_avena$Interaccion3 <- as.factor((paste(datos_avena[["Semilla"]], datos_avena[["Tratamiento"]], sep = " - ")))
str(datos_avena)

modelo<-formula(Rendimiento~Semilla+Tratamiento+Interaccion)
descriptiva<-aggregate(modelo,data=datos_avena,resumen)

str(descriptiva)
#Ahora se hara una función para poder graficar un factor u otro dependiendo del interés de cada caso.
#########Gráfica de interacción Trat vs Semilla
grafica_interaccion<-function(prefixjpg,factor_A_name,factor_B_name,estimate,li,ls,factor_A,factor_B,Intervalo=TRUE,
  letras=NULL,...){
  num_oro<-(1L+sqrt(5L))/2L
  if (!is.null(prefixjpg)) {
    jpeg(file.path(".","salidas","graficos",paste0(prefixjpg,".jpg")),units="cm",
    height=15L,width=num_oro*15L,res=600L,quality = 100L)
  }
  par(mar=c(5,4.5,4,4),xpd=TRUE)
  rule<-levels(factor_B)
  colores <- palette.colors(length(rule), "Tableau 10")
  ylim<-c(5 * floor(min(li) / 5), 5 * ceiling(max(ls) / 5))
  delta<-seq(0,length.out=length(rule),by=0.1)
  xlim<-c(1,length(rule)+delta[length(rule)])
  plot(y=estimate[factor_B==rule[1]],x=seq_along(estimate[factor_B==rule[1]]), axes = FALSE, ylim=ylim,
    xlab=factor_A_name,pch=18,col=colores[1],xlim=xlim,...)
  axis(1,seq_along(estimate[factor_B==rule[1]])+mean(delta),factor_A[factor_B==rule[1]],las=1,cex.axis=0.9,tick=FALSE)
  axis(2)
  for (i in 2:length(rule)) points(y=estimate[factor_B==rule[i]],x=seq_along(estimate[factor_B==rule[i]])+delta[i],col=colores[i],pch=18)
  if (Intervalo){
    for (i in 1:length(rule)){
      arrows (x0=seq_along(ls[factor_B==rule[i]])+delta[i] ,y0=ls[factor_B==rule[i]] , x1=seq_along(li[factor_B==rule[i]])+delta[i] , y1=li[factor_B==rule[i]] , angle = 90 , code = 3 ,col=colores[i],length = 0.05)
      arrows ( x0=seq_along(ls[factor_B==rule[i]])+delta[i],y0=ls[factor_B==rule[i]] , x1=seq_along(li[factor_B==rule[i]])+delta[i] , y1=li[factor_B==rule[i]] , angle = 20 , code = 3 ,col=colores[i],length = 0.05)
    }
  }
  if (!is.null(letras)){
    posicion_x <-as.integer(factor_A) + delta[as.integer(factor_B)]
    text(x = posicion_x,y = ls+1, labels = letras,cex=0.6,adj=0.5,col = "black")
  }
  legend(x=mean(xlim),y=ylim[2]+10,xjust = 0.5,legend = rule,title = factor_B_name,col = colores, pch = 18, bty = "n", pt.cex = 1.2, cex = 0.9,horiz=TRUE)
  if (!is.null(prefixjpg)) dev.off()
}

df<-descriptiva
y<-"Rendimiento"
trat<-"Tratamiento"
grafica_interaccion(prefixjpg="Todo_Tratamiento",
                    factor_A_name="Tratamiento",factor_B_name="Semilla",
                    estimate = df[[y]][, "Media"],li = df[[y]][, "Inferior"], ls = df[[y]][, "Superior"],factor_A =df[["Tratamiento"]],
                    factor_B=df[["Semilla"]],ylab=expression(Rendimiento~(bushels%.% acre^{-1})))

trat<-"Semilla"
grafica_interaccion(prefixjpg="Todo_Semilla",
                    factor_B_name="Tratamiento",factor_A_name="Semilla",
                    estimate = df[[y]][, "Media"],li = df[[y]][, "Inferior"], ls = df[[y]][, "Superior"],factor_A =df[["Semilla"]],
                    factor_B=df[["Tratamiento"]],ylab=expression(Rendimiento~(bushels%.% acre^{-1})))


#####################################
# 2. MODELACIÓN ESTADÍSTICA         #
#####################################
#modelo<-formula(Emergencia~Tratamiento+Bloque)


###############################
# 2.1 ANALISIS CLÁSICO        #
###############################

######################################################
# 2.1.1. Las varianzas homogeneas o hereogéneas      #

# NOTA IMPORTANTE:
#   ESTO SÓLO SE HACE SÍ POR TEORÍA TENEMOS DUDAS 
#   DE LA HOMOGENEIDAD/HETEROGENEIDAD DE LAS VARIANZAS.

#   ASÍ A CONTINUACIÓN SE PRESENTA EL CÓDIGO PARA
#   DETERMINAR HOMOGENEIDAD DE VARIANZAS 
#   POR RAZONES EMPÍRICAS.

# RECORDAR: 
#   LAS HIPÓTESIS NULAS JAMÁS SE PUEDEN PROBAR, 
#   SOLO SE PUEDEN RECHAZAR.
####################################################

#Es posible hacerlo pero no es tan fácil. Shukla (1972,1973)

######################################################
# 2.1.2. ANOVA varianza homogenea     #

# Ajuste del modelo mixto para diseño en parcelas divididas
# Parcela principal: Semilla | Subparcela: Tratamiento | Aleatorización por Bloque
library(lme4)
m <- lmer(Rendimiento ~ Semilla + Tratamiento + Semilla * Tratamiento 
            + (1|Bloque)+(1|Bloque:Semilla),
                    data = datos_avena)
summary(m)

anova_m<-anova(m)
anova_m

# Prueba de Shapiro-Wilk
sh<-shapiro.test(residuals(m))
sh

######################################################
# 2.1.3. Cálculo de los predichos obtenidos por mínimos cuadrados - LSMEAN     #
# Deben usarse en el caso de desbalance por repeticiones
media <- emmeans::emmeans(m,~ Tratamiento | Semilla)

# Convertir las medias predichas a data.frame para usarlo luego en la gráfica de interacción
df_lsmeans <- as.data.frame(media)

#######################################################
# 2.1.4. Prueba de comparacion múltiple     #
#Opcion 1: Usando la función TukeyHSD
library(multcomp)
library(multcompView)
letras <- multcomp::cld(media,adjust = "tukey", Letters = letters, 
  decreasing = TRUE, alpha = 0.05)
letras

#####################################
# 3. COMPLEMENTAR Y AJUSTAR GRÁFICO #
#####################################
####################################################################################
# Conversión del resultado a un data.frame
tabla_letras <- as.data.frame(letras)
# Eliminación de espacios adicionales en la columna de letras
tabla_letras$.group <- trimws(tabla_letras$.group)
# Visualización de la tabla final
tabla_letras

analisis_post_modelo <- merge(descriptiva,tabla_letras, by.x = c("Tratamiento","Semilla"),
 by.y = c("Tratamiento","Semilla"), all.x = TRUE)

analisis_post_modelo[["LS Mean"]] <- analisis_post_modelo[["emmean"]] 
analisis_post_modelo

##Colocándole las letras a las gráficas que ya tenemos elaboradas
#Version con intervalos se ve mas claro pero als letras complican la interpretación, o por lo menos en este caso no son tan claras.
grafica_interaccion(prefixjpg="ANOVA_letras_Todo_Semilla",
                    factor_B_name="Tratamiento",factor_A_name="Semilla",
                    estimate = analisis_post_modelo[["emmean"]],li = analisis_post_modelo[["lower.CL"]], ls = analisis_post_modelo[["upper.CL"]],
                    factor_A = analisis_post_modelo[["Semilla"]],
                    factor_B=analisis_post_modelo[["Tratamiento"]],letras=analisis_post_modelo[[".group"]],
                    ylab=expression(Rendimiento~(bushels%.% acre^{-1})))


############################################################################################################
##Esta parte es solo por efectos pedagógicos de programación, no es necesario para el análisis estadístico.
############################################################################################################

######################################################
# 2.1.3. Cálculo de los predichos obtenidos por mínimos cuadrados - LSMEAN     #
# Deben usarse en el caso de desbalance por repeticiones
media <- emmeans::emmeans(m,~ Semilla | Tratamiento)

# Convertir las medias predichas a data.frame para usarlo luego en la gráfica de interacción
df_lsmeans <- as.data.frame(media)

#######################################################
# 2.1.4. Prueba de comparacion múltiple     #
#Opcion 1: Usando la función TukeyHSD
tukey <- TukeyHSD(aov(m), "Tratamiento")
tukey

library(multcomp)
library(multcompView)
letras <- multcomp::cld(media,adjust = "tukey", Letters = letters, 
  decreasing = TRUE, alpha = 0.05)
letras

#####################################
# 3. COMPLEMENTAR Y AJUSTAR GRÁFICO #
#####################################
####################################################################################
# Conversión del resultado a un data.frame
tabla_letras <- as.data.frame(letras)
# Eliminación de espacios adicionales en la columna de letras
tabla_letras$.group <- trimws(tabla_letras$.group)
# Visualización de la tabla final
tabla_letras

analisis_post_modelo <- merge(descriptiva,tabla_letras, by.x = c("Tratamiento","Semilla"),
 by.y = c("Tratamiento","Semilla"), all.x = TRUE)

analisis_post_modelo[["LS Mean"]] <- analisis_post_modelo[["emmean"]] 
analisis_post_modelo

##Colocándole las letras a las gráficas que ya tenemos elaboradas
#Version con intervalos se ve mas claro pero als letras complican la interpretación, o por lo menos en este caso no son tan claras.
grafica_interaccion(prefixjpg="ANOVA_letras_Todo_Tratamiento",
                    factor_B_name="Semilla",factor_A_name="Tratamiento",
                    estimate = analisis_post_modelo[["emmean"]],li = analisis_post_modelo[["lower.CL"]], ls = analisis_post_modelo[["upper.CL"]],
                    factor_A = analisis_post_modelo[["Tratamiento"]],
                    factor_B=analisis_post_modelo[["Semilla"]],
                    ylab=expression(Rendimiento~(bushels%.% acre^{-1})),
                    letras=analisis_post_modelo[[".group"]])