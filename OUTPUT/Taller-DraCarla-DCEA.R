#Taller Dra. Carla- DCEA: Dibujando el espacio naranja.
#Hecho por: Ruth Melissa Cobos Ruiz#

#Paso 1: Pivotear datos

#Instalar paqueteria
install.packages("tidyverse")
install.packages("remotes")
remotes::install_github("cienciadedatos/datos")
install.packages("datos")

#Cargar paquetería
library("tidyverse")
library("datos")
library(datos)
library(tidyr)
library(dplyr)
library(readr)

#Instalar paquetería para cargar archivos xls y abrir libreria
install.packages("readxl")
library(readxl)

#Buscar la ruta del archivo xls
file.choose()

#Copiar ruta de la consola y guardar en variable
ruta_excel <-"E:\\TALLER LESLIE\\Estados-ICC-SAIC-A206A-2018.xlsx"

#Cómo mirar las hojas del excel
excel_sheets(ruta_excel)

#Importar los datos
final_boss <-read_excel(ruta_excel) 

#Visualizar encabezados dataframe
head(final_boss)

#Empezar a ordenar datos con la tabla4a (pivotar)- Completo 115 actividades
FB_PIVOTANTE = final_boss%>%
  pivot_longer(cols = c ("212312","236221","238121","315224","322230","323111","323119","323120","325510","325910","325992","327991","334220","334310","334610","339911","339930","339940","339950","339991","433311","433420","433430","435311","435312","463214","463218","465211","465214","465216","465311","465312","465313","465915","466313","466410","511111","511112","511121","511122","511131","511132","511141","511191","511192","511210","512111","512112","512113","512120","512130","512190","512230","512240","512250","512290","515110","515120","515210","517311","517312","517910","518210","519110","519121","519130","519190","531115","531119","532493","533110","541110","541190","541310","541320","541330","541340","541360","541370","541410","541420","541430","541490","541510","541721","541810","541820","541840","541850","541860","541870","541890","541920","541930","561410","611611","611631","611698","711111","711121","711131","711191","711211","711212","711311","711320","711410","711510","712111","712120","712131","712190","713941","812910","813230"), names_to = "industria", values_to = "A206A")

#Exportar resultado: tabla ordenada
write.csv(FB_PIVOTANTE, file = "FB_PIVOTANTE.csv")

#El archivo CSV resultante tiene los datos en 3 filas. Usar la función concatenar para dejar en una sola celda. Verificar que la columna de número sea realmente número (a veces aparecce NA)
#Hay que guardar el archivo para evitar las referencias antes de eliminar las mismas.
#Cuidar y verificar que los datos del archivo sean correctos pues si existen celdas en blanco aparece un NA igual puede contener caracteres especiales o al abrir el archivo convierte en exponenciales.

#Ver la ruta en donde se guardo
getwd()

#Paso 2: Obtener índices diversidad, concentración, especialización y gini.

#Instalar paquetería
install.packages("visNetwork")
install.packages("htmlwidgets")
install.packages("igraph")
install.packages("reshape")
install.packages("Matrix")
install.packages("RSiena")
install.packages("networkD3")
install.packages("curl")
install.packages("devtools")
devtools::install_github("PABalland/EconGeo", force = T)

#Cargar paquetería
#http://econ.geo.uu.nl/peeg/peeg1709.pdf
library (EconGeo)
library (igraph)

#Ingresar el dataframe original
file.choose()
m = read.csv("E:\\TALLER LESLIE\\FB_PIVOTANTE_concatenado.csv")
class(m)
names(m)

#Actualizar paquetería matriz
update.packages("Matrix")

#Obtener la matriz original # convertir un dataframe (lista) en matriz
mat = get.matrix(m)
head(mat)
mat 
#matriz de incidencias (original)

#Indicadores espaciales de concentración

?RCA
RCA
RCANOBIN <- as.data.frame(RCA (mat)) #location.quotient
RCABIN <- as.data.frame(RCA (mat, binary = TRUE)) #location.quotient

BALASSA_PROM <- as.data.frame(location.quotient.avg (mat))  #concentracion, RCA PROM EN LOS ESTADOS
LOCAT_GINI <- as.data.frame(locational.Gini (mat))  #concentracion, GINI EN LOS SECTORES
locational.Gini.curve (mat) #concentracion/desigualdad

BALASSA_PROM <- as.data.frame(location.quotient.avg (mat))  #concentracion, RCA PROM EN LOS ESTADOS
LOCAT_GINI <- as.data.frame(locational.Gini (mat))  #concentracion, GINI EN LOS SECTORES
locational.Gini.curve (mat) #concentracion/desigualdad

#In-put incidence matrix
HERFINDAHL <- as.data.frame(Herfindahl (mat))  #especializacion por estado
KRUGMAN <- as.data.frame(Krugman.index (mat))   #especializacion por estado
ENTROPIA <- as.data.frame(entropy(mat))  #diversidad por estado
DIVERSITY <- as.data.frame(EconGeo::diversity (mat, RCA = TRUE))   #diversidad por estados
DIVERSIDAD <- as.data.frame( MORc(mat, RCA = T, steps = 0))
GINI <- as.data.frame(Gini (mat))  #concentracion, GINI en los sectores

Gini (rowSums(mat))

#Exportar en formato de excel
write.csv (RCABIN, file="RCABIN-FINAL-MAR-2018.csv")
write.csv (BALASSA_PROM, file="BALASSA_PROM.csv")
write.csv (HERFINDAHL, file="HERFINDAHL.csv")
write.csv (KRUGMAN, file="KRUGMAN.csv")
write.csv (ENTROPIA, file="ENTROPIA.csv")
write.csv (DIVERSITY, file="DIVERSITY.csv")
write.csv (GINI, file="GINI.csv")

#Ver la ruta en donde se guardo
getwd()

#Paso 3: Obtener matriz de especialización

#Ingresar el dataframe original
file.choose()
m = read.csv("E:\\TALLER LESLIE\\FB_PIVOTANTE_concatenado.csv")

M <- as.data.frame(m)
class(M)
names(M)

#Obtener la matriz original # convertir un dataframe(lista) en matriz
MM = get.matrix(M)
head(MM)

#Exportar la matriz original en formato de excel
write.csv (MM, file="MM.csv")

#Ver la ruta en donde se guardo
getwd()

#Calcular el INDICE DE BALASA - VENTAJA COMPARATIVA REVELADA
RCABIN <-  RCA (MM, binary = TRUE)
class(RCABIN)

#Exportar la matriz de RCA en formato de excel
write.csv (RCABIN, file="RCABIN.csv")
getwd()

#Con la matriz RCA es factible calcular diversas metricas
DIVERSIDAD <- as.data.frame( MORc(MM, RCA = T, steps = 0))
UBICUIDAD_PROMEDIO <-  as.data.frame(MORc(MM, RCA = T, steps = 1))


#Calcular matriz de co ocurrencias entre ESPACIOS (MATRIZ DE ADYACENCIAS DE ESPACIOS)
co.occurrence (MM)
# co-ocurrencia entre productos t es transpuesta (MATRIZ DE ADYACENCIAS DE PRODUCTOS)
c = co.occurrence (t(MM))
head(c)


#SACAR HEATMAP DE LA MATRI RCA BINARIA
#install.packages("pheatmap")
install.packages("pheatmap ")
install.packages("pheatmap", dep=T)
library(pheatmap)

#Viridis, magma, plasma, cividis, inferno
install.packages("viridisLite")
library(viridis)
choose.files()
genes <- as.matrix(
  read.csv("E:\\TALLER LESLIE\\RCABIN.csv" ,
           sep = "," ,
           header = T,
           row.names = 1))

#Plotting with pheatmap!
pheatmap(genes)
