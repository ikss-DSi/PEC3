# ==============================================================================
# MIS PREGUNTAS · PEC 3 · Un hotel, dos clientes
# Autor: Iker Serrato
# Datos: hotel_bookings.csv (Antonio, Almeida y Nunes, 2019, CC BY 4.0).
# El script funciona solo: carga el CSV, lo limpia y responde mis preguntas.
# La limpieza sigue los mismos criterios que el notebook del curso (Minguillón,
# UOC), que no incluyo en el repositorio por ser material de la asignatura.
# Antes de ejecutarlo dejo el CSV en la misma carpeta y fijo esa carpeta con
# Session > Set Working Directory > To Source File Location.
# ==============================================================================

# Paquetes ---------------------------------------------------------------------
# Los cargo todos aquí arriba para ver de un vistazo qué necesita el script.
# La primera vez instalo los que faltan, uno por línea:
# install.packages("countrycode")
# install.packages("patchwork")
# install.packages("gridExtra")
# install.packages("jsonlite")
library(tidyverse)    # preparo las tablas con dplyr y dibujo con ggplot2
library(lubridate)    # trabajo con fechas: semanas, meses y día de la semana
library(countrycode)  # paso los códigos ISO de país a nombres en español
library(patchwork)    # junto el marimekko y su tabla en una sola figura
library(gridExtra)    # convierto la tabla en un objeto que se puede dibujar
library(jsonlite)     # exporto los datos que lee la página web

# Carga y limpieza --------------------------------------------------------------
# Leo el CSV tal como viene: 119.390 reservas y 32 columnas.
x <- read.csv("hotel_bookings.csv", stringsAsFactors = TRUE)

# Quito lo que no puede ser una reserva real, con los mismos criterios que el
# notebook del curso:
# - 5 o más adultos, niños o bebés: son grupos mal registrados o errores.
# - precio por noche de 0 o menos, o de 1.000 € o más (hay uno de 5.400 €).
# - estancias de 0 noches o reservas sin ninguna persona.
# Uso filter() y no corchetes porque filter() también descarta las 4 reservas
# sin dato de niños. Con corchetes, el notebook las convierte en 4 filas vacías
# y por eso allí salen 117.395 filas; aquí salen 117.391, las mismas reservas.
x <- x %>%
  filter(adults < 5, children < 5, babies < 5,
         adr > 0, adr < 1000,
         stays_in_week_nights + stays_in_weekend_nights > 0,
         adults + children + babies > 0)
nrow(x)  # 117.391

# Variables que uso en el resto del script:
# - is_local: Portugal frente al resto de países (P2).
# - dia: fecha de llegada, uniendo año, mes y día.
x$is_local <- ifelse(x$country == "PRT", "Portugal Resident", "International")
x$dia <- make_date(x$arrival_date_year,
                   match(as.character(x$arrival_date_month), month.name),
                   x$arrival_date_day_of_month)

# Preparación común ------------------------------------------------------------
# Me aseguro de que is_canceled sea un número: 0 no cancelada, 1 cancelada.
# Así puedo calcular tasas con mean().
x$cancel <- as.numeric(as.character(x$is_canceled))
# Ordeno los meses como en el calendario, porque R los ordena por abecedario.
x$mes <- factor(x$arrival_date_month, levels = month.name)
# Doy un color fijo a cada hotel en todas las gráficas: naranja el City y azul
# el Resort. Se distinguen también con daltonismo.
col_hotel <- c("City Hotel" = "#E07B39", "Resort Hotel" = "#2A7FBA")
# Para la cancelación elegí rojo y gris: el rojo llama la atención sobre lo que
# se pierde y el gris deja en segundo plano lo que sí llega.
col_estado <- c("No cancelado" = "#C8C8C8", "Cancelado" = "#E15759")

# ------------------------------------------------------------------------------
# P1. ¿Las reservas con niños se concentran en las vacaciones escolares?
# Mi hipótesis: sí, en julio y agosto, y más en el Resort que en el City.
# Uso el % de reservas con niños y no el número, porque en verano hay más
# reservas de todo tipo. Con el % veo si las familias pesan más, no solo si hay
# más gente.
# Me quedo con las reservas no canceladas, porque el artículo (p. 45) avisa de
# que las personas y el país son más fiables en las que llegaron al check-in.
# ------------------------------------------------------------------------------
x$con_ninos <- (x$children + x$babies) > 0

p1 <- x %>%
  filter(cancel == 0) %>%
  group_by(hotel, mes) %>%
  summarise(pct_ninos = mean(con_ninos) * 100, n = n(), .groups = "drop")

g <- ggplot(p1, aes(x = mes, y = pct_ninos, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = col_hotel) +
  scale_y_continuous(limits = c(0, NA), labels = function(v) paste0(v, " %")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "¿Cuándo viajan las familias?",
       subtitle = "% de reservas no canceladas con niños o bebés, por mes de llegada",
       x = NULL, y = "% de reservas con niños", colour = NULL)
print(g)

# P1b. ¿Cambia el calendario según el país? Comparo Portugal con Reino Unido.
# Cada línea suma 100 %, así que comparo cuándo viajan y no cuántos son.
p1b <- x %>%
  filter(cancel == 0, con_ninos, country %in% c("PRT", "GBR")) %>%
  count(country, mes) %>%
  group_by(country) %>%
  mutate(pct = n / sum(n) * 100)

g <- ggplot(p1b, aes(x = mes, y = pct, colour = country, group = country)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("PRT" = "#1B9E77", "GBR" = "#7570B3"),
                      labels = c("PRT" = "Portugal", "GBR" = "Reino Unido")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "¿Viajan las familias portuguesas y británicas en los mismos meses?",
       subtitle = "Reparto por mes de las reservas con niños de cada país (cada línea suma 100 %)",
       x = NULL, y = "% de las reservas con niños del país", colour = NULL)
print(g)

# ------------------------------------------------------------------------------
# P2. ¿Los clientes portugueses cancelan más que los extranjeros?
# Mi hipótesis: sí, porque un viaje cerca de casa se decide y se deshace más
# fácil. Para comprobarlo separo por tipo de depósito y miro si la diferencia
# se mantiene. Las variantes P2a a P2e van justo después.
# ------------------------------------------------------------------------------
# Tasa de cancelación general de cada origen
x %>%
  filter(!is.na(is_local)) %>%
  group_by(is_local) %>%
  summarise(tasa_cancel = round(mean(cancel) * 100, 1), n = n())

# Tasa por tipo de depósito. Es la segunda explicación posible y la miro
# después de descartar el hotel en P2c.
p2 <- x %>%
  filter(!is.na(is_local)) %>%
  group_by(is_local, deposit_type) %>%
  summarise(tasa = mean(cancel) * 100, n = n(), .groups = "drop")
print(p2)

g <- ggplot(p2, aes(x = deposit_type, y = tasa, fill = is_local)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(tasa), " %\nn = ", n)),
            position = position_dodge(0.8), vjust = -0.2, size = 3) +
  scale_fill_manual(values = c("Portugal Resident" = "#1B9E77",
                               "International" = "#BBBBBB"),
                    labels = c("Portugal Resident" = "Portugal",
                               "International" = "Extranjero")) +
  scale_y_continuous(limits = c(0, 115), breaks = seq(0, 100, 25),
                     labels = function(v) paste0(v, " %")) +
  theme_minimal() +
  labs(title = "¿Cancelan más los portugueses? Depende del depósito",
       subtitle = "% de reservas canceladas por tipo de depósito y origen",
       x = "Tipo de depósito", y = "% canceladas", fill = NULL)
print(g)

# ------------------------------------------------------------------------------
# P2a. Mejoro la gráfica del notebook: ¿cancelan más los clientes portugueses?
# Cambié la leyenda por palabras, puse el rojo para lo cancelado y el gris para
# lo demás, escribí el % cancelado dentro de la barra y el total de cada grupo
# en el eje. Los NA los llamo «Sin país (NULL)» y la nota recoge el aviso del
# artículo sobre el país.
# ------------------------------------------------------------------------------
canc_origen <- x %>%
  mutate(origen = case_when(is_local == "Portugal Resident" ~ "Portugal",
                            is_local == "International" ~ "Extranjero",
                            TRUE ~ "Sin país (NULL)"),
         estado = ifelse(cancel == 1, "Cancelado", "No cancelado")) %>%
  count(origen, estado) %>%
  group_by(origen) %>%
  mutate(total = sum(n), pct = n / total * 100) %>%
  ungroup() %>%
  mutate(origen = factor(origen, levels = c("Extranjero", "Portugal", "Sin país (NULL)")),
         # pongo primero «No cancelado» para que quede arriba y lo cancelado abajo
         estado = factor(estado, levels = c("No cancelado", "Cancelado")))

totales <- canc_origen %>% distinct(origen, total)
etiquetas_x <- setNames(paste0(totales$origen, "\n(n = ",
                               format(totales$total, big.mark = ".", trim = TRUE), ")"),
                        totales$origen)

g <- ggplot(canc_origen, aes(x = origen, y = pct, fill = estado)) +
  geom_col(width = 0.7) +
  geom_text(data = filter(canc_origen, estado == "Cancelado"),
            aes(y = pct / 2, label = paste0(round(pct), " %")),
            colour = "white", fontface = "bold", size = 5) +
  scale_fill_manual(values = col_estado, breaks = c("Cancelado", "No cancelado")) +
  scale_x_discrete(labels = etiquetas_x) +
  scale_y_continuous(breaks = seq(0, 100, 25), labels = function(v) paste0(v, " %")) +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank()) +
  labs(title = "¿Cancelan más los clientes portugueses?",
       subtitle = "% de reservas canceladas según el país registrado del cliente",
       x = NULL, y = "% de reservas", fill = NULL,
       caption = "El país se confirma en el check-in (Antonio et al., 2019, p. 45).")
print(g)

# ------------------------------------------------------------------------------
# P2b. Mejoro el marimekko del notebook: cancelación por hotel.
# En el original el color repetía el hotel, así que lo uso para cancelado o no.
# Escribo el % y el número de reservas dentro de cada bloque y explico el ancho
# en el eje X: el ancho es el peso del hotel y el alto, el % cancelado.
# Lo construyo con geom_rect porque así controlo los anchos y las etiquetas.
# ------------------------------------------------------------------------------
mk <- x %>%
  mutate(estado = ifelse(cancel == 1, "Cancelado", "No cancelado")) %>%
  count(hotel, estado) %>%
  group_by(hotel) %>%
  mutate(total = sum(n), pct = n / total * 100) %>%
  ungroup()

anchos <- mk %>%
  distinct(hotel, total) %>%
  mutate(share = total / sum(total) * 100,
         xmax = cumsum(share), xmin = xmax - share, xmid = (xmin + xmax) / 2)

mk <- mk %>%
  left_join(anchos, by = c("hotel", "total")) %>%
  mutate(estado = factor(estado, levels = c("Cancelado", "No cancelado"))) %>%
  arrange(hotel, estado) %>%                 # lo cancelado queda abajo
  group_by(hotel) %>%
  mutate(ymax = cumsum(pct), ymin = ymax - pct) %>%
  ungroup() %>%
  mutate(color_texto = ifelse(estado == "Cancelado", "white", "grey20"))

g <- ggplot(mk) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = estado),
            colour = "white", linewidth = 1.5) +
  geom_text(aes(x = xmid, y = (ymin + ymax) / 2, colour = color_texto,
                label = paste0(round(pct), " %\n(",
                               format(n, big.mark = ".", trim = TRUE), " reservas)")),
            fontface = "bold", size = 4) +
  scale_colour_identity() +
  scale_fill_manual(values = col_estado, breaks = c("Cancelado", "No cancelado")) +
  scale_x_continuous(breaks = anchos$xmid,
                     labels = paste0(anchos$hotel, "\n", round(anchos$share),
                                     " % de las reservas (n = ",
                                     format(anchos$total, big.mark = ".", trim = TRUE), ")"),
                     expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 100, 25), labels = function(v) paste0(v, " %"),
                     expand = c(0, 0)) +
  theme_minimal() +
  theme(panel.grid = element_blank()) +
  labs(title = "¿Qué hotel acumula más cancelaciones?",
       subtitle = "Ancho de cada columna = peso del hotel en el total; alto = % cancelado",
       x = NULL, y = "% de reservas del hotel", fill = NULL)
print(g)

# ------------------------------------------------------------------------------
# P2c. Variable de confusión: ¿cancelan más los portugueses, o cancela más el
# City Hotel y los portugueses lo heredan porque van sobre todo allí?
#
# La pregunta salió de dos gráficas. En la de países vi que dos tercios de las
# reservas portuguesas van al City Hotel. En el marimekko vi que el City cancela
# más: 42 % frente a 28 %. Si las dos cosas son ciertas, el 58 % de Portugal
# podría venir del hotel y no del origen del cliente.
#
# Para comprobarlo comparo Portugal con los extranjeros dentro de cada hotel.
# Si la diferencia desaparece, era el hotel. Si se mantiene en los dos, el
# origen pesa por sí mismo.
# La línea discontinua es la tasa media de cada hotel: si solo importara el
# hotel, las dos barras de cada panel quedarían cerca de esa línea.
# Resultado: la diferencia se mantiene (City 67 % frente a 27 %, Resort 43 %
# frente a 17 %), así que descarto que el hotel la explique.
# ------------------------------------------------------------------------------

# Primero miro la composición: ¿qué % de cada hotel son reservas portuguesas?
x %>%
  filter(!is.na(is_local)) %>%
  count(hotel, is_local) %>%
  group_by(hotel) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

# Después, la tasa de cancelación por hotel y origen
conf <- x %>%
  filter(!is.na(is_local)) %>%
  mutate(origen = ifelse(is_local == "Portugal Resident", "Portugal", "Extranjero")) %>%
  group_by(hotel, origen) %>%
  summarise(tasa = mean(cancel) * 100, n = n(), .groups = "drop")
print(conf)

tasa_hotel <- x %>%
  filter(!is.na(is_local)) %>%
  group_by(hotel) %>%
  summarise(tasa_media = mean(cancel) * 100)

g <- ggplot(conf, aes(x = origen, y = tasa)) +
  geom_col(width = 0.6, fill = col_estado[["Cancelado"]]) +
  geom_hline(data = tasa_hotel, aes(yintercept = tasa_media),
             linetype = "dashed", colour = "grey30") +
  geom_text(data = tasa_hotel,
            aes(x = 0.5, y = tasa_media, label = paste0("media del hotel: ", round(tasa_media), " %")),
            hjust = 0, vjust = -0.5, size = 3, colour = "grey30", inherit.aes = FALSE) +
  geom_text(aes(label = paste0(round(tasa), " %")), vjust = 1.5,
            colour = "white", fontface = "bold", size = 5) +
  geom_text(aes(y = 0, label = paste0("n = ", format(n, big.mark = ".", trim = TRUE))),
            vjust = -0.5,fontface = "bold", colour = "white", size = 3.5) +
  facet_wrap(~ hotel) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(v) paste0(v, " %")) +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(),
        strip.text = element_text(face = "bold", size = 12)) +
  labs(title = "¿Es el origen del cliente o es el hotel?",
       subtitle = "% de reservas canceladas por origen, dentro de cada hotel",
       x = NULL, y = "% de reservas canceladas",
       caption = "Se excluyen las reservas sin país (NULL).")
print(g)

# ------------------------------------------------------------------------------
# P2d. Alternativa al marimekko por país. Es la gráfica que va en el PDF.
# Elegí barras horizontales ordenadas por % cancelado, con Portugal en rojo, el
# resto en gris y el número de reservas al lado de cada barra. Con 15 países se
# lee mejor que el marimekko, donde Portugal aplasta al resto.
# ------------------------------------------------------------------------------

canc_pais <- x %>%
  filter(!is.na(country)) %>%
  group_by(country) %>%
  summarise(tasa = mean(cancel) * 100, n = n(), .groups = "drop") %>%
  filter(n >= 1000) %>%
  mutate(nombre = countrycode(country, origin = "iso3c", destination = "cldr.name.es"),
         nombre = ifelse(is.na(nombre), country, nombre),   # si un código no se traduce, dejo el código
         nombre = reorder(nombre, tasa),
         destacado = ifelse(country == "PRT", "Portugal", "Resto"))

# Pongo dos medias: con Portugal (38 %) y sin Portugal (22,8 %). Con una sola
# media, Portugal la arrastraba hacia arriba y parecía menos raro de lo que es.
# La distancia entre las dos líneas enseña justo ese efecto.
media_con <- x %>%
  filter(country %in% canc_pais$country) %>%
  summarise(m = mean(cancel) * 100) %>% pull(m)

media_sin <- x %>%
  filter(country %in% canc_pais$country, country != "PRT") %>%
  summarise(m = mean(cancel) * 100) %>% pull(m)

arriba <- nrow(canc_pais)

g <- ggplot(canc_pais, aes(x = tasa, y = nombre, fill = destacado)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = media_sin, linetype = "dashed", colour = "grey40") +
  annotate("text", x = 5, y = arriba + 0.9,
           label = paste0("Media sin Portugal: ", round(media_sin), " %"),
           fontface = "bold", hjust = -0.05, size = 3, colour = "grey40") +
  geom_vline(xintercept = media_con, linetype = "dotted", linewidth = 0.8,
             colour = col_estado[["Cancelado"]]) +
  annotate("text", x = media_con, y = arriba + 1.6,
           label = paste0("Media con Portugal: ", round(media_con), " %"),
           fontface = "bold", hjust = -0.05, size = 3, colour = col_estado[["Cancelado"]]) +
  geom_text(aes(label = paste0(round(tasa, 1), " %  (n = ",
                               format(n, big.mark = ".", trim = TRUE), ")")),
            hjust = -0.05, size = 3.2, colour = "grey20") +
  scale_fill_manual(values = c("Portugal" = col_estado[["Cancelado"]], "Resto" = "#BBBBBB")) +
  scale_x_continuous(limits = c(0, 80), breaks = seq(0, 75, 25),
                     labels = function(v) paste0(v, " %"), expand = c(0, 0)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 2.2))) +
  theme_minimal() +
  theme(legend.position = "none",
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(size = 10)) +
  labs(title = "Portugal cancela mucho más que cualquier otro país",
       subtitle = "% de reservas canceladas por país registrado (países con al menos 1.000 reservas)",
       x = "% de reservas canceladas", y = NULL,
       caption = "El país se confirma en el check-in (Antonio et al., 2019, p. 45).")
print(g)



# ------------------------------------------------------------------------------
# P2e. Marimekko por país ordenado, con una tabla al lado (idea mía).
# En el original las etiquetas de % se amontonan en los países pequeños. Por
# eso solo rotulo el % cancelado en los países anchos (5 % de las reservas o
# más) y pongo todos los valores en una tabla al lado, en el mismo orden que las
# columnas, de más a menos cancelación.
# La tabla además traduce los códigos ISO y sirve de versión accesible, como
# propone Carmen Torrecillas.
# ------------------------------------------------------------------------------

mkp <- x %>%
  filter(!is.na(country)) %>%
  group_by(country) %>%
  summarise(n = n(), canc = sum(cancel), .groups = "drop") %>%
  filter(n >= 1000) %>%
  mutate(tasa = canc / n * 100) %>%
  arrange(desc(tasa)) %>%
  mutate(share = n / sum(n) * 100,
         xmax = cumsum(share), xmin = xmax - share, xmid = (xmin + xmax) / 2)

# Dibujo dos rectángulos por país: lo cancelado abajo, de 0 a la tasa, y lo
# no cancelado arriba, de la tasa a 100.
rects <- bind_rows(
  mkp %>% transmute(country, xmin, xmax, xmid, share, ymin = 0,    ymax = tasa, estado = "Cancelado"),
  mkp %>% transmute(country, xmin, xmax, xmid, share, ymin = tasa, ymax = 100,  estado = "No cancelado"))

g_mk <- ggplot(rects) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = estado),
            colour = "white", linewidth = 0.8) +
  geom_text(data = filter(rects, estado == "Cancelado", share >= 5),
            aes(x = xmid, y = ymax / 2, label = paste0(round(ymax), " %")),
            colour = "white", fontface = "bold", size = 4) +
  scale_fill_manual(values = col_estado, breaks = c("Cancelado", "No cancelado")) +
  scale_x_continuous(breaks = mkp$xmid, labels = mkp$country, expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 100, 25), labels = function(v) paste0(v, " %"),
                     expand = c(0, 0)) +
  theme_minimal() +
  theme(panel.grid = element_blank(),
        legend.position = "top",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8)) +
  labs(x = "País (ancho = n.º de reservas)", y = "% de reservas del país", fill = NULL)

# Tabla con los mismos países y en el mismo orden que las columnas
coma <- function(v) format(round(v, 1), nsmall = 1, decimal.mark = ",")
tabla <- mkp %>%
  mutate(pais = countrycode(country, origin = "iso3c", destination = "cldr.name.es"),
         pais = ifelse(is.na(pais), country, pais)) %>%
  transmute(`Código` = country,
            `País` = pais,
            `Reservas` = format(n, big.mark = ".", trim = TRUE),
            `% cancelado` = paste0(coma(tasa), " %"),
            `% no cancelado` = paste0(coma(100 - tasa), " %"))

tg <- tableGrob(tabla, rows = NULL,
                theme = ttheme_minimal(base_size = 9,
                                       core = list(fg_params = list(hjust = 0, x = 0.05)),
                                       colhead = list(fg_params = list(hjust = 0, x = 0.05))))

g <- g_mk + wrap_elements(tg) +
  plot_layout(widths = c(2, 1.3)) +
  plot_annotation(title = "¿Qué países cancelan más?",
                  subtitle = "Países con al menos 1.000 reservas, ordenados de más a menos cancelación",
                  caption = "El país se confirma en el check-in (Antonio et al., 2019, p. 45).")
print(g)
# Para que quepa la tabla amplío el panel Plots con el botón Zoom, o exporto la
# figura a 1400 x 700 píxeles.


# ------------------------------------------------------------------------------
# P3. En las reservas con niños (sin contar bebés), ¿viajan 1 o 2 adultos?
# Mi hipótesis: casi siempre 2 adultos.
# El límite es que los datos no dicen parentesco ni sexo, así que «1 adulto» no
# significa padre o madre.
# Ojo: aquí solo hay reservas no canceladas, así que esta gráfica no dice nada
# sobre si las familias cancelan más o menos. (Me equivoqué al leerla así: en el
# Resort las familias cancelan más, 35,9 % frente a 27,2 %.)
# ------------------------------------------------------------------------------
p3 <- x %>%
  filter(cancel == 0, children > 0) %>%
  count(hotel, adults) %>%
  group_by(hotel) %>%
  mutate(pct = n / sum(n) * 100)
print(p3)

g <- ggplot(p3, aes(x = factor(adults), y = pct, fill = hotel)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), " %")),
            position = position_dodge(0.8), vjust = -0.3, size = 3) +
  scale_fill_manual(values = col_hotel) +
  theme_minimal() +
  labs(title = "¿Con cuántos adultos viajan los niños?",
       subtitle = "Reservas no canceladas con al menos un niño (sin contar bebés)",
       x = "Número de adultos en la reserva", y = "% de reservas del hotel", fill = NULL)
print(g)

# ------------------------------------------------------------------------------
# P4. ¿Por qué hay tantas cancelaciones el mismo día?
# Esta pregunta me la propuso la IA y la compruebo aquí; va en la tabla de uso
# de la IA. En las reservas canceladas, reservation_status_date es el día en que
# se canceló, no el día de llegada. Por eso el 21-10-2015 no es un pico de
# llegadas: el pico de llegadas es el 5-12-2015.
# ------------------------------------------------------------------------------
x$fecha_estado <- as.Date(as.character(x$reservation_status_date))

canc_dia <- x %>% filter(cancel == 1) %>% count(fecha_estado, sort = TRUE)
head(canc_dia, 10)

g <- ggplot(canc_dia, aes(x = fecha_estado, y = n)) +
  geom_col(width = 1, fill = "#666666") +
  theme_minimal() +
  labs(title = "Cancelaciones registradas cada día",
       x = "Día de la cancelación", y = "Reservas canceladas")
print(g)

# ¿Quién canceló el 21-10-2015? Miro hotel, depósito, segmento, país y agencia
dia_raro <- x %>% filter(cancel == 1, fecha_estado == as.Date("2015-10-21"))
nrow(dia_raro)
table(dia_raro$hotel)
table(dia_raro$deposit_type)
table(dia_raro$market_segment)
head(sort(table(dia_raro$country), decreasing = TRUE), 5)
head(sort(table(dia_raro$agent), decreasing = TRUE), 5)
table(dia_raro$dia)            # para qué días de llegada eran esas reservas
summary(dia_raro$lead_time)

# ------------------------------------------------------------------------------
# P5. Llegadas frente a cancelaciones en el tiempo (idea mía).
# Coloco cada reserva en su semana de llegada prevista y la separo en efectiva,
# en gris, o cancelada, en rojo. La altura total son las reservas previstas
# para esa semana y la parte roja, las que se perdieron.
# Uso la misma escala Y en los dos paneles, sin free_y. Con free_y cada panel
# tenía su propio eje y dos picos muy distintos parecían iguales: engañaba.
# Quito la primera y la última semana porque están incompletas.
# ------------------------------------------------------------------------------

sem <- x %>%
  mutate(semana = floor_date(dia, unit = "week", week_start = 1),
         estado = factor(ifelse(cancel == 1, "Cancelado", "No cancelado"),
                         levels = c("No cancelado", "Cancelado"))) %>%  # lo cancelado abajo
  count(hotel, semana, estado) %>%
  filter(semana > min(semana), semana < max(semana))

g <- ggplot(sem, aes(x = semana, y = n, fill = estado)) +
  geom_area(position = "stack", alpha = 0.9) +
  facet_wrap(~ hotel, ncol = 1) +                  # misma escala Y en los dos paneles
  scale_fill_manual(values = col_estado, breaks = c("Cancelado", "No cancelado")) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  theme_minimal() +
  theme(legend.position = "top",
        strip.text = element_text(face = "bold", size = 12),
        axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "¿Cuántas reservas se pierden cada semana?",
       subtitle = "Reservas por semana de llegada prevista: efectivas (gris) y canceladas (rojo)",
       x = NULL, y = "Reservas por semana", fill = NULL)
print(g)

# P5b. La misma información en % cancelado por semana, para ver si hay épocas
# en las que se cancela más.
tasa_sem <- sem %>%
  group_by(hotel, semana) %>%
  summarise(tasa = sum(n[estado == "Cancelado"]) / sum(n) * 100, .groups = "drop")

g <- ggplot(tasa_sem, aes(x = semana, y = tasa, colour = hotel)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = col_hotel) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  scale_y_continuous(limits = c(0, 100), labels = function(v) paste0(v, " %")) +
  theme_minimal() +
  theme(legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "¿En qué épocas se cancela más?",
       subtitle = "% de reservas canceladas por semana de llegada prevista",
       x = NULL, y = "% canceladas", colour = NULL)
print(g)

# ------------------------------------------------------------------------------
# P6. ¿Más llegadas significa más ocupación? (pregunta mía)
# Las llegadas cuentan cuántas reservas empiezan un día; la ocupación, cuántas
# habitaciones están ocupadas cada noche. Si en el Resort la gente se queda más
# noches, puede tener pocas llegadas y estar igual de lleno.
# Uso solo reservas no canceladas, porque las canceladas no ocupan nada.
# Supongo que 1 reserva es 1 habitación. El precio de ese supuesto es que no
# puedo dar un % de ocupación real, porque el dataset no dice cuántas
# habitaciones tiene cada hotel: solo cuento habitaciones ocupadas por noche.
# ------------------------------------------------------------------------------
efect <- x %>%
  filter(cancel == 0) %>%
  mutate(noches = stays_in_week_nights + stays_in_weekend_nights)

# P6a. ¿Dónde duran más las estancias? Calculo los totales por hotel.
efect %>%
  group_by(hotel) %>%
  summarise(reservas = n(),
            noches_totales = sum(noches),
            media_noches = round(mean(noches), 1),
            mediana_noches = median(noches))

# P6b. Duración mediana por mes de llegada. Uso la mediana porque unas pocas
# estancias muy largas inflan la media.
dur_mes <- efect %>%
  group_by(hotel, mes) %>%
  summarise(mediana = median(noches), .groups = "drop")

g <- ggplot(dur_mes, aes(x = mes, y = mediana, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = col_hotel) +
  scale_y_continuous(limits = c(0, NA), breaks = 0:7) +
  theme_minimal() +
  theme(legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "¿Cuántas noches se quedan los clientes?",
       subtitle = "Mediana de noches por reserva no cancelada, según el mes de llegada",
       x = NULL, y = "Noches (mediana)", colour = NULL)
print(g)

# P6c. Habitaciones ocupadas cada noche.
# uncount() repite cada reserva tantas veces como noches tiene, así que me queda
# una fila por noche y basta con contarlas.
ocup <- efect %>%
  select(hotel, dia, noches) %>%
  uncount(noches, .id = "k") %>%
  mutate(noche = dia + (k - 1)) %>%
  count(hotel, noche, name = "habitaciones") %>%
  filter(noche >= as.Date("2015-07-01"), noche <= as.Date("2017-08-31"))

techo <- ocup %>% group_by(hotel) %>% summarise(max = max(habitaciones))
print(techo)

g <- ggplot(ocup, aes(x = noche, y = habitaciones, colour = hotel)) +
  geom_line(linewidth = 0.4) +
  geom_hline(data = techo, aes(yintercept = max, colour = hotel),
             linetype = "dashed", linewidth = 0.5) +
  facet_wrap(~ hotel, ncol = 1) +                 # misma escala Y en los dos paneles
  scale_colour_manual(values = col_hotel) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  theme_minimal() +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold", size = 12),
        axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "¿Más llegadas significa más ocupación?",
       subtitle = "Habitaciones ocupadas cada noche (reservas no canceladas). Línea discontinua = máximo observado",
       x = NULL, y = "Habitaciones ocupadas",
       caption = "Supuesto: 1 reserva = 1 habitación. El dataset no indica la capacidad de cada hotel.")
print(g)


# ------------------------------------------------------------------------------
# P6d. ¿Cuántas noches dura cada estancia? Reparto completo por hotel.
# La mediana de P6b esconde que el Resort tiene dos picos: 1 noche (23,0 %) y
# 7 noches (15,6 %). Aquí nace mi insight.
# Uso el % dentro de cada hotel porque el City tiene muchas más reservas.
# Agrupo 8 noches o más en una sola barra para que la cola no ocupe todo el eje.
# ------------------------------------------------------------------------------
noches_dist <- efect %>%
  mutate(noches_g = ifelse(noches >= 8, "8+", as.character(noches)),
         noches_g = factor(noches_g, levels = c(as.character(1:7), "8+"))) %>%
  count(hotel, noches_g) %>%
  group_by(hotel) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

g <- ggplot(noches_dist, aes(x = noches_g, y = pct, fill = hotel)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = paste0(format(round(pct, 1), decimal.mark = ","), " %")),
            position = position_dodge(0.8), vjust = -0.4, size = 3) +
  scale_fill_manual(values = col_hotel) +
  scale_y_continuous(limits = c(0, 30), labels = function(v) paste0(v, " %"),
                     expand = c(0, 0)) +
  theme_minimal() +
  theme(legend.position = "top",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()) +
  labs(title = "Ciudad: escapadas cortas. Playa: escapadas o una semana entera",
       subtitle = "% de reservas no canceladas de cada hotel según el número de noches",
       x = "Noches de estancia", y = "% de reservas del hotel", fill = NULL)
print(g)

# ------------------------------------------------------------------------------
# P6e. Resort: ¿quién reserva 1, 2 o 7 noches?
# Comparo el perfil de cada duración en las reservas no canceladas del Resort.
# Aquí salen los dos clientes: el de 1 noche es portugués en un 61 % y reserva
# con 2 días; el de 7 noches es británico o irlandés en un 55 % y reserva con
# 123 días.
# ------------------------------------------------------------------------------
resort <- efect %>%
  filter(hotel == "Resort Hotel") %>%
  mutate(duracion = case_when(noches == 1 ~ "1 noche",
                              noches == 2 ~ "2 noches",
                              noches %in% 3:6 ~ "3-6 noches",
                              noches == 7 ~ "7 noches",
                              TRUE ~ "8+ noches"),
         verano = month(dia) %in% 6:9,
         sabado = wday(dia, week_start = 1) == 6)

perfil <- resort %>%
  group_by(duracion) %>%
  summarise(reservas = n(),
            pct_portugal = round(mean(country == "PRT", na.rm = TRUE) * 100),
            pct_gbr_irl = round(mean(country %in% c("GBR", "IRL"), na.rm = TRUE) * 100),
            antelacion_mediana = median(lead_time),
            pct_verano = round(mean(verano) * 100),
            pct_llega_sabado = round(mean(sabado) * 100),
            precio_mediano = median(adr),
            pct_repetidos = round(mean(is_repeated_guest) * 100),
            pct_corporate = round(mean(market_segment == "Corporate") * 100))
print(perfil, width = Inf)

# ------------------------------------------------------------------------------
# P6f. ¿El empate entre 2 y 7 noches es casualidad o depende de la época?
# Mi hipótesis: las de 2 noches se reparten por todo el año y las de 7 se
# concentran en verano. Se confirma, y además las de 1 noche son el espejo de
# las de 7: altas de octubre a marzo y bajas en verano.
# Cada línea suma 100 %, así que muestra cuándo llega cada estancia, no cuántas.
# ------------------------------------------------------------------------------
epoca <- resort %>%
  filter(duracion %in% c("1 noche", "2 noches", "7 noches")) %>%
  count(duracion, mes) %>%
  group_by(duracion) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

g <- ggplot(epoca, aes(x = mes, y = pct, colour = duracion, group = duracion)) +
  annotate("rect", xmin = 5.5, xmax = 9.5, ymin = -Inf, ymax = Inf,
           fill = "#F2E6C9", alpha = 0.5) +                     # franja de junio a septiembre
  annotate("text", x = 7.5, y = 17.5, label = "verano", colour = "grey40", size = 3.5) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("1 noche" = "#9E9E9E",
                                 "2 noches" = "#8FB9DC",
                                 "7 noches" = "#0B3C6E")) +
  scale_x_discrete() +                    # lo necesito porque el rectángulo usa posiciones numéricas
  scale_y_continuous(limits = c(0, 18), labels = function(v) paste0(v, " %")) +
  theme_minimal() +
  theme(legend.position = "top",
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Resort: ¿cuándo llega cada tipo de estancia?",
       subtitle = "Reparto por mes de llegada de las reservas no canceladas (cada línea suma 100 %)",
       x = NULL, y = "% de las reservas de esa duración", colour = NULL)
print(g)

# ------------------------------------------------------------------------------
# P7. Precio mediano por noche del Resort según el mes (escena 2 de la página).
# Con esto compruebo la tensión de la historia: las llegadas no llegan a
# duplicarse, pero el precio pasa de 47 € en enero a 180 € en agosto.
# ------------------------------------------------------------------------------
precio_mes <- efect %>%
  filter(hotel == "Resort Hotel") %>%
  group_by(mes) %>%
  summarise(precio_mediano = median(adr), reservas = n(), .groups = "drop")
print(precio_mes)

g <- ggplot(precio_mes, aes(x = mes, y = precio_mediano, group = 1)) +
  geom_line(linewidth = 1, colour = "#0B3C6E") +
  geom_point(size = 2, colour = "#0B3C6E") +
  geom_text(aes(label = paste0(round(precio_mediano), " €")), vjust = -0.8, size = 3) +
  scale_y_continuous(limits = c(0, 200), labels = function(v) paste0(v, " €")) +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "En agosto el Resort cobra casi 4 veces más que en enero",
       subtitle = "Precio mediano por noche, reservas no canceladas, por mes de llegada",
       x = NULL, y = "Precio mediano por noche")
print(g)

# ------------------------------------------------------------------------------
# P8. ¿Reservan lo mismo el cliente de 1 noche y el de 7?
# Comparo tipo de habitación, Half Board (desayuno y una comida) y cambio de habitación en las
# reservas no canceladas del Resort. Los tipos de habitación vienen con códigos
# anonimizados (A, D, E…), así que solo puedo decir cuál es más barata por su
# precio mediano, no qué habitación es.
# ------------------------------------------------------------------------------
uno_siete <- efect %>%
  filter(hotel == "Resort Hotel", noches %in% c(1, 7)) %>%
  mutate(estancia = ifelse(noches == 1, "1 noche", "7 noches"))

# Precio mediano de cada tipo de habitación, para saber cuál es la más barata
efect %>%
  filter(hotel == "Resort Hotel") %>%
  group_by(reserved_room_type) %>%
  summarise(precio_mediano = median(adr), reservas = n(), .groups = "drop") %>%
  arrange(precio_mediano)

# Tabla resumen: un rasgo por fila y una columna por estancia
tabla_p8 <- uno_siete %>%
  group_by(estancia) %>%
  summarise(`Habitación tipo A` = mean(reserved_room_type == "A") * 100,
            `Tipo D` = mean(reserved_room_type == "D") * 100,
            `Tipo E` = mean(reserved_room_type == "E") * 100,
            `Half Board (desayuno y una comida)` = mean(meal == "HB") * 100,
            `Otra habitación distinta de la reservada` =
              mean(as.character(reserved_room_type) != as.character(assigned_room_type)) * 100,
            .groups = "drop") %>%
  pivot_longer(-estancia, names_to = "rasgo", values_to = "pct") %>%
  mutate(pct = round(pct)) %>%
  pivot_wider(names_from = estancia, values_from = pct)
print(tabla_p8)

# ==============================================================================
# 8. DATOS PARA LA PÁGINA DEL STORYTELLING (escenas 1 a 7)
# Uso solo las reservas no canceladas del Resort (la tabla efect de P6).
# Calculo cada escena aquí, en R, y al final lo exporto todo a un único JSON que
# lee la página HTML. Así cada cifra de la página sale de este script.
# ==============================================================================

res <- efect %>%
  filter(hotel == "Resort Hotel") %>%
  mutate(country = as.character(country),
         noches14 = pmin(noches, 14),                    # deslizador de 1 a 14 (14 significa 14 o más)
         grupo = case_when(noches == 1 ~ "1",
                           noches == 2 ~ "2",
                           noches <= 6 ~ "3-6",
                           noches == 7 ~ "7",
                           TRUE ~ "8+"),
         grupo = factor(grupo, levels = c("1", "2", "3-6", "7", "8+")),
         origen = case_when(country == "PRT" ~ "Portugal",
                            country %in% c("GBR", "IRL") ~ "Reino Unido e Irlanda",
                            TRUE ~ "Resto"),
         verano = month(dia) %in% 6:9)                   # verano = de junio a septiembre

# Escena 1. Llegadas por semana. Quito la primera y la última porque están incompletas.
e1 <- res %>%
  mutate(semana = floor_date(dia, unit = "week", week_start = 1)) %>%
  count(semana, name = "llegadas") %>%
  filter(semana > min(semana), semana < max(semana))

# Escena 2. Precio mediano por mes de llegada
e2 <- res %>%
  group_by(mes) %>%
  summarise(precio = median(adr), reservas = n(), .groups = "drop")

# Escena 3. Reparto de las estancias por noches, de 1 a 14 o más
e3 <- res %>%
  count(noches14, name = "reservas") %>%
  mutate(pct = reservas / sum(reservas) * 100)

# Escena 4. Perfil del cliente para cada posición del deslizador (1 a 14 o más noches)
e4 <- res %>%
  group_by(noches14) %>%
  summarise(reservas = n(),
            pct_portugal = mean(origen == "Portugal") * 100,
            pct_gbr_irl = mean(origen == "Reino Unido e Irlanda") * 100,
            pct_verano = mean(verano) * 100,
            pct_repetidos = mean(is_repeated_guest) * 100,
            pct_media_pension = mean(meal == "HB") * 100,             # Half Board (desayuno y una comida): 5 % en 1 noche, 33 % en 7
            pct_hab_a = mean(reserved_room_type == "A") * 100,       # habitación A, la más barata (los códigos están anonimizados)
            antelacion_mediana = median(lead_time),
            precio_mediano = median(adr),
            .groups = "drop")
print(e4, n = Inf, width = Inf)

# Escena 5. Origen del cliente según la duración (barras al 100 %)
e5 <- res %>%
  count(noches14, origen) %>%
  group_by(noches14) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

# Escena 6. Antelación por grupo de duración. Exporto cada valor suelto porque
# el violín necesita toda la distribución, no solo la mediana.
e6 <- res %>% select(grupo, lead_time)
e6 %>% group_by(grupo) %>%
  summarise(mediana = median(lead_time), pct_mas_90 = mean(lead_time > 90) * 100)

# Escena 7. Tabla de duración por mes (cada duración suma 100 %)
e7 <- res %>%
  count(grupo, mes) %>%
  group_by(grupo) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

# Escena 6b. Qué reserva cada cliente: tabla bajo el violín (misma idea que P8)
e8 <- res %>%
  filter(noches %in% c(1, 7)) %>%
  mutate(estancia = ifelse(noches == 1, "1 noche", "7 noches")) %>%
  group_by(estancia) %>%
  summarise(`Habitación tipo A (la más barata)` = mean(reserved_room_type == "A") * 100,
            `Habitación tipo D` = mean(reserved_room_type == "D") * 100,
            `Habitación tipo E` = mean(reserved_room_type == "E") * 100,
            `Contratan Half Board (desayuno y una comida)` = mean(meal == "HB") * 100,
            `Les dieron otra habitación distinta de la reservada` =
              mean(as.character(reserved_room_type) != as.character(assigned_room_type)) * 100,
            .groups = "drop") %>%
  pivot_longer(-estancia, names_to = "rasgo", values_to = "pct")
print(e8)

# Exporto todo a un JSON que guardo junto a index.html
datos_web <- list(
  fuente = "Antonio, Almeida y Nunes (2019). Reservas no canceladas del Resort Hotel, jul-2015 a ago-2017.",
  e1_llegadas_semana = e1 %>% mutate(semana = as.character(semana)),
  e2_precio_mes = e2 %>% mutate(mes = as.character(mes)),
  e3_noches = e3,
  e4_perfil = e4,
  e5_origen = e5,
  e6_antelacion = e6 %>% mutate(grupo = as.character(grupo)),
  e7_calor = e7 %>% mutate(grupo = as.character(grupo), mes = as.character(mes)),
  e8_reserva = e8
)
write_json(datos_web, "datos_storytelling.json", dataframe = "rows",
           digits = 2, auto_unbox = TRUE, pretty = FALSE)
cat("Guardado datos_storytelling.json en", getwd(), "\n")
