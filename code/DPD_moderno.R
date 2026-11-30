rm(list=ls(all=TRUE))
library(writexl)
#Generando estructuras de carpetas
# Eliminar la carpeta salidas y todo su contenido
# if (dir.exists(file.path(".", "salidas"))) {
#   unlink(file.path(".", "salidas"), recursive = TRUE)
# }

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
  letras=NULL,bayes=NULL,...){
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
  if (!is.null(bayes)) {
    posicion_x <-as.integer(factor_A) + delta[as.integer(factor_B)]
    text(x = posicion_x,y = ls+1, labels = format(round(pbest2,4), nsmall=4),cex=0.6,adj=0.5,col = "black")
    text(x = posicion_x,y = li-1, labels = format(round(pworst2,4), nsmall=4),cex=0.6,adj=0.5,col = "black")
  }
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
# 2.2 ANALISIS MODERNO        #
###############################
library(MCMCglmm)

##Prueba de homogenedida de varianzas aprox. Lo cierto es que prueba plausibliidad de modelos.
set.seed(458796)

m0 <- MCMCglmm(Rendimiento ~ Semilla + Tratamiento + Semilla * Tratamiento, random = ~  Bloque:Semilla,
                    data = datos_avena, nitt = 1e6L, verbose = FALSE)
#Explorando posible efecto de heterogeneidad
residuales<- datos_avena[["Rendimiento"]] - predict(m0)
var_res_trat <- aggregate(x = residuales,
                          by = list(Semilla = datos_avena[["Semilla"]]),
                          FUN = var)

print(var_res_trat)


m1 <- MCMCglmm(Rendimiento ~ Semilla + Tratamiento + Semilla * Tratamiento, random = ~  Bloque:Semilla,
                    data = datos_avena, rcov=~idh(Semilla):units,nitt = 1e6L, verbose = FALSE)
                    
#' 
#' Interpretación:
#' 
#' - Menor DIC: mejor ajuste considerando complejidad.
#' - $\Delta$DIC < 2: evidencia débil a favor de m1.
#' - $\Delta$DIC entre 3 y 7: evidencia moderada a favor de m1.
#' - $\Delta$DIC > 10: evidencia fuerte a favor de m1.
#

m0$DIC
m1$DIC
delta_DIC <- m0$DIC - m1$DIC
delta_DIC

# Modelo escogido
m <-m1

## Cálculo de los predichos obtenidos Bayes - Bayesian Linear Prediction
# Predicciones de todas las iteraciones MCMC
tmp<- m[["X"]] %*% t(m[["Sol"]])
grupo <- datos_avena[["Interaccion"]]
indices <- split(seq_len(nrow(tmp)), grupo)

MCMC_trt <- lapply(indices, function(i) colMeans(tmp[i, , drop = FALSE]))

#Resumen de distribucion *a posteriori*
resumenMCMC<-lapply(MCMC_trt,function(x) c(mean(x),HPDinterval(as.mcmc(x),prob=0.90)))
resumenMCMC<-do.call(rbind,resumenMCMC)
colnames(resumenMCMC)<-c("Est Bayes", "lower.HPD", "upper.HPD")

MatrixMCMC<-as.matrix(do.call(cbind,MCMC_trt))
rank_MatrixMCMC<-apply(MatrixMCMC,1L,rank)
pbest<-rowSums(rank_MatrixMCMC==nlevels(grupo))/ncol(rank_MatrixMCMC)
pworst<-rowSums(rank_MatrixMCMC==1)/ncol(rank_MatrixMCMC)

pbest_c<-format(round(pbest,4L), nsmall=4L) 
pworst_c<-format(round(pworst,4L), nsmall=4L)

# Probabilidad condicional a un factor de interés, en este caso la semilla. 
# Se puede hacer para cualquier factor.
#Regenerando los factores nuevamente
nombre<-levels(datos_avena[["Interaccion"]])
factores <- do.call(rbind,strsplit(nombre, " - ", fixed = TRUE))
##Otra opcion
# factores <- expand.grid(Tratamiento = unique(datos_avena$Tratamiento), Localidad   = unique(datos_avena$Localidad))
# interaccion<- interaction(factores,sep=" - ")

pbest
conjunta<-split(pbest,factores[,1])
condicional<-lapply(conjunta,function (x) if (sum(x)>0) x/sum(x) else 0)
pbest2<-unsplit(condicional,factores[,1])

conjunta<-split(pworst,factores[,1])
condicional<-lapply(conjunta,function (x) if (sum(x)>0) x/sum(x) else 0)
pworst2<-unsplit(condicional,factores[,1])

pbest2_c<-format(round(pbest2,4L), nsmall=4L) 
pworst2_c<-format(round(pworst2,4L), nsmall=4L)

#Nuevo probabilidad de superar un valor de referencia
p_ref<-sapply(MCMC_trt,function(x) sum(x > 50L) / length(x))
p_ref_c<-sapply(p_ref,function(x) format(round(x,4L), nsmall=4L))

#Nuevo probabilidad de superar el testigo Compuesto
# p_check<-sapply(MCMC_trt,function(x) sum(x > MCMC_trt[["Compuesto"]]) / length(x))
# p_check_c<-sapply(p_check,function(x) format(round(x,4L), nsmall=4L))
# p_check_c["A"]<-""
#Juntando complementos
complementos<-data.frame(Interaccion=rownames(resumenMCMC), Semilla=factores[,1], Tratamiento=factores[,2], 
  resumenMCMC, pbest=pbest2_c, pworst=pworst2_c, pref=p_ref_c)

#####################################
# 3. COMPLEMENTAR Y AJUSTAR GRÁFICO #
#####################################
analisis_post_modelo <- merge(descriptiva,complementos, by.x = c("Tratamiento","Semilla"),
 by.y = c("Tratamiento","Semilla"), all.x = TRUE)

analisis_post_modelo[["E Bayes"]] <- analisis_post_modelo[["Est.Bayes"]] 

factor_B_name<-"Tratamiento"
factor_A_name<-"Semilla"
estimate <- analisis_post_modelo[["E Bayes"]] 
li <- analisis_post_modelo[["lower.HPD"]] 
ls <- analisis_post_modelo[["upper.HPD"]] 
factor_A <- as.factor(factores[,1])
factor_B <- as.factor(factores[,2])
num_oro<-(1L+sqrt(5L))/2L
prefixjpg<-"Bayes_Todo_Semilla_plus_Condicional"
jpeg(file.path(".","salidas","graficos",paste0(prefixjpg,".jpg")),units="cm",
height=15L,width=num_oro*15L,res=600L,quality = 100L)
  par(mar=c(5,4.5,4,4),xpd=TRUE)
  rule<-levels(factor_B)
  colores <- palette.colors(length(rule), "Tableau 10")
  ylim<-c(5 * floor(min(li) / 5), 5 * ceiling(max(ls) / 5))
  delta<-seq(0,length.out=length(rule),by=0.1)
  xlim<-c(1,length(rule)+delta[length(rule)])
  plot(y=estimate[factor_B==rule[1]],x=seq_along(estimate[factor_B==rule[1]]), axes = FALSE, ylim=ylim, ylab=expression(Rendimiento~(bushels%.% acre^{-1})), xlab=factor_A_name,pch=18,col=colores[1],xlim=xlim)
  axis(1,seq_along(estimate[factor_B==rule[1]])+mean(delta),factor_A[factor_B==rule[1]],las=1,cex.axis=0.9,tick=FALSE)
  axis(2)
  for (i in 2:length(rule)) points(y=estimate[factor_B==rule[i]],x=seq_along(estimate[factor_B==rule[i]])+delta[i],col=colores[i],pch=18)
  for (i in 1:length(rule)){
    arrows (x0=seq_along(ls[factor_B==rule[i]])+delta[i] ,y0=ls[factor_B==rule[i]] , x1=seq_along(li[factor_B==rule[i]])+delta[i] , y1=li[factor_B==rule[i]] , angle = 90 , code = 3 ,col=colores[i],length = 0.05)
    arrows ( x0=seq_along(ls[factor_B==rule[i]])+delta[i],y0=ls[factor_B==rule[i]] , x1=seq_along(li[factor_B==rule[i]])+delta[i] , y1=li[factor_B==rule[i]] , angle = 20 , code = 3 ,col=colores[i],length = 0.05)
  }
  posicion_x <-as.integer(factor_A) + delta[as.integer(factor_B)]
  text(x = posicion_x,y = ls+1, labels = format(round(pbest2,4), nsmall=4),cex=0.6,adj=0.5,col = "black")
  text(x = posicion_x,y = li-1, labels = format(round(pworst2,4), nsmall=4),cex=0.6,adj=0.5,col = "black")
  legend(x=mean(xlim),y=ylim[2]+10,xjust = 0.5,legend = rule,title = factor_B_name,col = colores, pch = 18, bty = "n", pt.cex = 1.2, cex = 0.9,horiz=TRUE)
dev.off()


