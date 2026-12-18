[README.MD](https://github.com/user-attachments/files/36567807/README.MD)
# Campo natural y mejoramientos forrajeros en Uruguay

La app muestra cuánto de la superficie de pastoreo de cada departamento es campo natural y cuánto son mejoramientos forrajeros, entre los años agrícolas 2018/19 y 2024/25.

App publicada: https://connect.posit.cloud/lzapatal/content/01a28aba-0e43-f2a8-ab6e-f7dc2669e0ae

## Qué se puede hacer
- Filtrar por departamento, tipo de superficie y rango de años.
- Resumen: cantidad de departamentos, hectáreas y porcentaje promedio, con un gráfico de barras.
- Evolución: gráfico interactivo del porcentaje a lo largo de los años.
- Mapa: porcentaje por departamento en el último año elegido.
- Tabla:datos filtrados, con buscador.

## Datos
- Fuente: DIEA-MGAP, Anuario Estadístico Agropecuario (cuadros 226_4_001 y 226_4_002).
- Archivo: `datos/superficie_pastoreo_long.csv`, en formato largo (una fila por departamento, año y tipo de superficie).
- El porcentaje se calcula sobre el total de pastoreo (campo natural + mejoramientos) de cada departamento y año.

## Cómo correrla
Instalar los paquetes:
   `install.packages(c("shiny", "bslib", "ggplot2", "plotly", "leaflet", "DT"))`
   Run App


Autora
Lucia Zapata - Trabajo final del curso "Visualización interactiva de datos con R y Shiny" (FCS, Udelar), 2026.
