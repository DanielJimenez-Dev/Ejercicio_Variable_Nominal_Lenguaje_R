#######################################
# Ejercicio: Variable nominal - Tablas de frecuencias
# Variables a crear:
# - Plataforma_trabajo
# - Tickets_Soporte
# - Tiempo _Conexion_min
# Alumno: Daniel Alberto Jimenez Valderrama
# Commision: 12
#######################################

# Cargamos la libreria readxl para leer Excel del ejercicio

#install.packages("readxl")

library(readxl)

# leemos el archivo Excel desde la ruta en windows.

ruta_archivo <- "C:\\Users\\jimen\\OneDrive\\Documentos\\Pragramacion_R\\Ejercicio_VariableNominal_lenguaje_R\\DatosDeFrecuencia_VariableNominal.xlsx"

# variable datos con la lectura del archivo ruta_archivo
datos <- read_excel(ruta_archivo)

# miramos la estructura y primeras filas para confirmar las columnas
str(datos)
head(datos)

#Creamos la tabla de frecuencias: plataforma_trabajo
# Importante resaltar que solo se crea la frecuencia absoluta y relativa.
# La frecuencia acumulada no coresponde por que no hay orden entre las categorias.

# table() cuenta cuantas veces aparece cada categoria (FA)
fa_plataforma <- table(datos$Plataforma_Trabajo)

# prop.table() divide cada conteo por el total para obtener propórciones (FR)
fr_plataforma <- prop.table(fa_plataforma)

# Armamos un data.frame para ver en tabla.
tabla_plataforma <- data.frame(
  Plataforma = names(fa_plataforma),
  Frecuencia_Absoluta = as.vector(fa_plataforma),
  Frecuencia_Relativa = round(as.vector(fr_plataforma), 3),
  Porcentaje = round(as.vector(fr_plataforma) * 100, 1)
)

# Mostramos el resultado
print("Tabla de frecuencias - Plataforma_Trabajo")
print(tabla_plataforma)

# Creamos la Tabla de frecuencia: Tickets_Soporte
# Para esto requerimos de frecuencia absoluta, relativa y cumulada.

fa_tickets <- table(datos$Tickets_Soporte)
fr_tickets <- prop.table(fa_tickets)
facum_tickets <- cumsum(fr_tickets)

# Genermaos el data.frame ordenado por el valor del tickets

tabla_tickets <- data.frame(
  Tickets_Soporte = as.numeric(names(fa_tickets)),
  Frecuencia_Absoluta = as.vector(fa_tickets),
  Frecuencia_Relativa = round(as.vector(fr_tickets), 3),
  Frecuencia_Acumulada = round(as.vector(facum_tickets), 3)
)

# Mostramos los resultados
print("Tabla de frecuencias - Tickets_Soporte")
print(tabla_tickets)

# Creamos tabla de frecuencia, requerimos:
# Agrupamos clases/intervalos utilizando cut
# acumulamos FA, FR, F. ACUMULADA

# Elegimos cuantas clases queremos (5)
K_clases <- 5

# Utilizamos cut para crear intervalos automaticos, debemos pasar breaks a k-clases
# Incluimos un lowest = True para que el minimo quede dentro del primer intervalo

intervalos <- cut(
  x = datos$Tiempo_Conexion_Min,
  breaks = K_clases,
  include.lowest = TRUE
)

# Indicamos la Frecuencia Absoluta por intervalos
fa_conexion <- table(intervalos)
# Indicamos la Frecuencia Relativa por intervalos
fr_conexion <- prop.table(fa_conexion)
# Indicamos la Frecuencia Acumulada (Sobre la frecuencia relativa)
facum_conexion <- cumsum(fr_conexion)

# Armamos la tabla final
tabla_conexion <- data.frame(
  Intervalo = names(fa_conexion),
  Frecuencia_Absoluta = as.vector(fa_conexion),
  Frecuecia_Relativa = round(as.vector(fr_conexion), 3),
  Frecuencia_Acumulada = round(as.vector(facum_conexion), 3),
  Porcentaje = round(as.vector(fr_conexion) * 100, 1)
)

# Mostramos resultado
print("Tabla de frecuencia - Timpo_conexion_min (agrupado en clases)")
print(tabla_conexion)




