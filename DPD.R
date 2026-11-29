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

#Ahora se hara una función para poder graficar un factor u otro dependiendo del interés de cada caso.
#########Gráfica de interacción Trat vs Semilla
grafica_interaccion<-function(prefix,factor_A_name,factor_B_name,estimate,li,ls,factor_A,factor_B,Intervalo=TRUE,letras=NULL){
  jpeg(file = paste0(prefix,"_medias_v",".jpeg"), width = 5.5*1200*num_aureo, height = 5.5*1200,
          quality = 100, units = "px", res = 1200)
  oldpar<-par(no.readonly=TRUE)
  on.exit(par(oldpar))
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
  dev.off()
}

df<-descriptiva
y<-"Rendimiento"
trat<-"Tratamiento"
grafica_interaccion(prefix="Todo_Tratamiento",
                    factor_A_name="Tratamiento",factor_B_name="Semilla",
                    estimate = df[[y]][, "MEAN"],li = df[[y]][, "LI"], ls = df[[y]][, "LS"],factor_A =df[["Tratamiento"]],
                    factor_B=df[["Semilla"]])

trat<-"Semilla"
grafica_interaccion(prefix="Todo_Semilla",
                    factor_B_name="Tratamiento",factor_A_name="Semilla",
                    estimate = df[[y]][, "MEAN"],li = df[[y]][, "LI"], ls = df[[y]][, "LS"],factor_A =df[["Semilla"]],
                    factor_B=df[["Tratamiento"]])



