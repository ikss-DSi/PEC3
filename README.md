# Un hotel, dos clientes

**PEC 3 · Visualización de datos · Iker Serrato**

Storytelling: **https://ikss-dsi.github.io/PEC3/**

## La idea

El Resort del Algarve vive de dos clientes opuestos, el portugués de una noche en invierno y el británico de una semana en verano, así que necesita dos estrategias y no una.

La historia va dirigida a la dirección comercial y de marketing del Resort. Por eso uso porcentajes y medianas, y un mensaje por pantalla, sin tests ni jerga.

## Qué hay en este repositorio

| Archivo | Qué es |
| --- | --- |
| `index.html` | La página del storytelling, con Plotly.js. Lee los datos de `datos_storytelling.json`. |
| `datos_storytelling.json` | Los datos ya calculados que dibuja la página. Lo genera `mis_preguntas.R`. |
| `mis_preguntas.R` | Mi código en R: carga y limpia el CSV, responde mis preguntas y exporta el JSON. |
| `hotel_bookings.csv` | Los datos originales (ver Fuente y licencia). |

## Cómo reproducirlo

1. Descarga el repositorio y abre `mis_preguntas.R` en RStudio.
2. Fija la carpeta de trabajo: *Session > Set Working Directory > To Source File Location*.
3. Instala los paquetes la primera vez: `tidyverse`, `countrycode`, `patchwork`, `gridExtra` y `jsonlite`.
4. Ejecuta `source("mis_preguntas.R", echo = TRUE, encoding = "UTF-8")`.

El script limpia los datos y se queda con **117.391 reservas** (de 119.390). Quita las reservas de 5 o más adultos, niños o bebés, las de precio por noche de 0 o menos o de 1.000 € o más, y las de 0 noches o sin personas. Al final guarda `datos_storytelling.json` en la misma carpeta.

La limpieza sigue los criterios del notebook del curso *Visual analytics of hotel bookings data* (Minguillón, UOC). No lo incluyo porque es material de la asignatura.

La página carga el JSON con `fetch`, así que no funciona abriendo `index.html` con doble clic. Hay que verla en GitHub Pages o con un servidor local, por ejemplo `python -m http.server`.

## Mis preguntas

Escribí estas tres preguntas antes de consultar a la IA:

| N.º | Pregunta | Resultado |
| --- | --- | --- |
| P1 | ¿Las reservas con niños se concentran en las vacaciones escolares? | Sí: el pico está en julio y agosto (Resort 16,6 % y 19,7 %), con repuntes en febrero y diciembre. |
| P2 | ¿Los clientes portugueses cancelan más que los extranjeros? | Sí: 58 % frente a 24 %, también dentro de cada hotel. Lo descarto como historia porque el país de las canceladas no es fiable (Antonio et al., 2019, p. 45). |
| P3 | En las reservas con niños, ¿viajan 1 o 2 adultos? | Casi siempre 2: el 86 % en los dos hoteles. |

Mientras exploraba los datos aparecieron más preguntas: la ocupación, la duración de las estancias, quién reserva 1 o 7 noches y en qué meses. De ahí salió el insight.

## Estructura de la historia

Uso la copa de martini (Segel y Heer, 2010). Las escenas 1 a 3 son guiadas y las 4 a 7 se exploran con un deslizador de noches.

0. Portada: un hotel, dos clientes.
1. El Resort recibe reservas todas las semanas del año.
2. Pero en agosto cobra casi 4 veces más que en enero.
3. La estancia más común es 1 noche, y hay otro pico en 7 (con «adivina primero»).
4. Quiénes son: dumbbell de rasgos entre 1 noche y la estancia elegida.
5. De dónde vienen: barras al 100 % por origen, con el total de reservas de cada duración.
6. Con cuánta antelación: violín por duración y tabla de lo que reserva cada uno.
7. Cuándo vienen: líneas de 1, 2 y 7 noches por mes y tabla de todas las duraciones.
8. Dos clientes, dos estrategias.
9. Cómo lo hice y lo que dejé fuera.

Debajo de cada gráfico hay una descripción y una tabla con los datos, para que la historia se pueda leer sin ver los gráficos.

## Uso de la IA

Usé Claude Opus 5.5 (Anthropic) como tutor: para entender gráficos y sintaxis de R, para validar insights y para montar el esqueleto de la página. Comprobé en R todas las cifras. La elección del insight, el diseño y las conclusiones son mías. El detalle está en la tabla de uso de IA del PDF de entrega.

## Fuente y licencia

Datos: Antonio, N., de Almeida, A. y Nunes, L. (2019). Hotel booking demand datasets. *Data in Brief, 22*, 41-49. https://doi.org/10.1016/j.dib.2018.11.126. Publicados con licencia **CC BY 4.0**.

Solo uso las reservas no canceladas del Resort para la historia, porque el país se confirma en el check-in.
