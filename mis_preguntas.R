# ==============================================================================
# 7. MIS PREGUNTAS (añadir al final de hotel_bookings.R)
# Ejecutar DESPUÉS de todo el notebook (secciones 1 a 6): usa x, is_local y dia.
# ==============================================================================

library(tidyverse)

# Preparación común ------------------------------------------------------------
# En la sección 4, is_canceled se convirtió en factor: lo paso a número 0/1
x$cancel <- as.numeric(as.character(x$is_canceled))
# Meses en orden de calendario (por defecto R los ordena alfabéticamente)
x$mes <- factor(x$arrival_date_month, levels = month.name)
# Un color fijo para cada hotel en TODAS las gráficas (seguro para daltonismo)
col_hotel <- c("City Hotel" = "#E07B39", "Resort Hotel" = "#2A7FBA")
# Colores de cancelación elegidos por Rodrigo: rojo = cancelado, gris = no cancelado
col_estado <- c("No cancelado" = "#C8C8C8", "Cancelado" = "#E15759")

# ------------------------------------------------------------------------------
# P1. ¿Las reservas con niños se concentran en las vacaciones escolares?
# Hipótesis: sí, en julio y agosto, y más en el Resort que en el City.
# Uso % de reservas con niños (no el número) porque en verano hay más reservas
# de todo tipo; con el % veo si las familias pesan más, no solo si hay más gente.
# Solo reservas no canceladas: el artículo (p. 45) avisa de que personas y país
# son más fiables en las que llegaron al check-in.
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

# P1b. ¿Cambia el calendario según el país? Portugal frente a Reino Unido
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
# (P2a a P2e van justo después de este bloque)
# Hipótesis: sí, porque viajar cerca se decide y se deshace más fácil.
# Validación: separo por tipo de depósito para ver si la diferencia se mantiene.
# ------------------------------------------------------------------------------
# Tasa general
x %>%
  filter(!is.na(is_local)) %>%
  group_by(is_local) %>%
  summarise(tasa_cancel = round(mean(cancel) * 100, 1), n = n())

# Tasa por tipo de depósito (segunda explicación posible, para después de P2c)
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
# P2a. Gráfica del notebook mejorada: ¿Cancelan más los clientes portugueses?
# Cambios frente al original: leyenda con palabras, rojo = cancelado y gris = no
# cancelado, % de canceladas dentro de la barra, total de cada grupo en el eje,
# NA explicados como "Sin país (NULL)" y nota con la advertencia del artículo.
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
         # "No cancelado" primero para que quede arriba y "Cancelado" abajo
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
# P2b. Marimekko del notebook mejorado: cancelación por hotel
# Cambios: color = cancelado / no cancelado (antes repetía el hotel), % y número
# de reservas dentro de cada bloque, y el ancho explicado en el eje X.
# Lo construyo con geom_rect para controlar anchos y etiquetas.
# Ancho de la columna = % de reservas del hotel; alto = % canceladas o no.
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
  arrange(hotel, estado) %>%                 # Cancelado abajo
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
# City Hotel y los portugueses, como van sobre todo allí, lo heredan?
#
# Cómo surgió la pregunta: en la gráfica de países vi que dos tercios de las
# reservas portuguesas van al City Hotel. En el marimekko vi que el City Hotel
# cancela más (42 % frente a 28 %). Si las dos cosas son ciertas, el 58 % de
# Portugal podría deberse al hotel y no al origen del cliente.
#
# Cómo se comprueba: comparo Portugal frente a extranjeros DENTRO de cada hotel.
# - Si dentro de cada hotel la diferencia desaparece -> era el hotel (confusión).
# - Si se mantiene en los dos hoteles -> el origen pesa por sí mismo.
# La línea discontinua es la tasa media de cada hotel: si solo importara el
# hotel, las dos barras de cada panel estarían cerca de esa línea.
# ------------------------------------------------------------------------------

# 1) Composición: ¿qué % de cada hotel son reservas portuguesas?
x %>%
  filter(!is.na(is_local)) %>%
  count(hotel, is_local) %>%
  group_by(hotel) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

# 2) Tasa de cancelación por hotel y origen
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
# P2d. Alternativa al marimekko por país (candidata para el HTML)
# Barras horizontales ordenadas por % cancelado: Portugal en rojo, resto en gris,
# n al lado de cada barra y línea con la media de todos los países mostrados.
# Con 15 categorías se lee mejor que el marimekko, donde PRT aplasta al resto.
# ------------------------------------------------------------------------------
library(countrycode)

canc_pais <- x %>%
  filter(!is.na(country)) %>%
  group_by(country) %>%
  summarise(tasa = mean(cancel) * 100, n = n(), .groups = "drop") %>%
  filter(n >= 1000) %>%
  mutate(nombre = countrycode(country, origin = "iso3c", destination = "cldr.name.es"),
         nombre = ifelse(country == "CHN", "China", nombre),   # por si algún código no se traduce
         nombre = reorder(nombre, tasa),
         destacado = ifelse(country == "PRT", "Portugal", "Resto"))

# Dos medias de referencia: con y sin Portugal (Portugal arrastra la media general)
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
# P2e. Marimekko por país ordenado + tabla al lado (idea de Rodrigo)
# Problema del original: las etiquetas de % se amontonan en los países pequeños.
# Solución: en el gráfico solo se rotula el % cancelado en los países anchos
# (>= 5 % de las reservas) y TODOS los valores van en una tabla al lado, en el
# mismo orden que las columnas (de más a menos cancelación).
# La tabla además traduce los códigos ISO y sirve de versión accesible del gráfico.
# Paquetes nuevos (solo la primera vez): install.packages("patchwork")
#                                        install.packages("gridExtra")
# ------------------------------------------------------------------------------
library(patchwork)
library(gridExtra)

mkp <- x %>%
  filter(!is.na(country)) %>%
  group_by(country) %>%
  summarise(n = n(), canc = sum(cancel), .groups = "drop") %>%
  filter(n >= 1000) %>%
  mutate(tasa = canc / n * 100) %>%
  arrange(desc(tasa)) %>%
  mutate(share = n / sum(n) * 100,
         xmax = cumsum(share), xmin = xmax - share, xmid = (xmin + xmax) / 2)

# Dos rectángulos por país: cancelado abajo (0 a tasa) y no cancelado arriba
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

# Tabla con los mismos países y en el mismo orden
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
# Consejo: amplía el panel Plots (botón Zoom) o exporta en 1400 x 700 px para que quepa la tabla.


# ------------------------------------------------------------------------------
# P3. En las reservas con niños (sin contar bebés), ¿viajan 1 o 2 adultos?
# Hipótesis: casi siempre 2 adultos.
# Límite: los datos no dicen parentesco ni sexo; "1 adulto" no es "padre/madre".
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
# P4 (surgida con IA, comprobada aquí). ¿Por qué tantas cancelaciones el mismo día?
# reservation_status_date = día en que se canceló (para las canceladas).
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

# ¿Quién canceló el 21-10-2015?
dia_raro <- x %>% filter(cancel == 1, fecha_estado == as.Date("2015-10-21"))
nrow(dia_raro)
table(dia_raro$hotel)
table(dia_raro$deposit_type)
table(dia_raro$market_segment)
head(sort(table(dia_raro$country), decreasing = TRUE), 5)
head(sort(table(dia_raro$agent), decreasing = TRUE), 5)
table(dia_raro$dia)            # ¿para qué días de llegada eran?
summary(dia_raro$lead_time)

# ------------------------------------------------------------------------------
# P5. Llegadas frente a cancelaciones en el tiempo (idea de Rodrigo)
# Cada reserva se coloca en la SEMANA DE LLEGADA prevista y se separa en
# efectiva (gris) o cancelada (rojo). Apilado: la altura total = reservas
# previstas para esa semana; la parte roja = las que se perdieron.
# Escala Y FIJA (sin free_y) para comparar los dos hoteles de verdad.
# Quito la primera y la última semana porque están incompletas.
# ------------------------------------------------------------------------------
library(lubridate)

sem <- x %>%
  mutate(semana = floor_date(dia, unit = "week", week_start = 1),
         estado = factor(ifelse(cancel == 1, "Cancelado", "No cancelado"),
                         levels = c("No cancelado", "Cancelado"))) %>%  # Cancelado abajo
  count(hotel, semana, estado) %>%
  filter(semana > min(semana), semana < max(semana))

g <- ggplot(sem, aes(x = semana, y = n, fill = estado)) +
  geom_area(position = "stack", alpha = 0.9) +
  facet_wrap(~ hotel, ncol = 1) +                  # escala Y común a los dos paneles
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

# P5b. La misma información como % cancelado por semana (¿hay épocas peores?)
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
# P6. ¿Más llegadas significa más ocupación? (pregunta de Rodrigo)
# Llegadas = cuántas reservas EMPIEZAN un día. Ocupación = cuántas habitaciones
# están ocupadas cada NOCHE. Si en el Resort la gente se queda más noches,
# puede tener pocas llegadas y estar igual de lleno.
# Solo reservas no canceladas (las canceladas no ocupan nada).
# Supuesto: 1 reserva = 1 habitación. El dataset NO dice cuántas habitaciones
# tiene cada hotel, así que no puedo calcular un % de ocupación real, solo
# habitaciones ocupadas por noche.
# ------------------------------------------------------------------------------
efect <- x %>%
  filter(cancel == 0) %>%
  mutate(noches = stays_in_week_nights + stays_in_weekend_nights)

# P6a. ¿Dónde duran más las estancias? Totales por hotel
efect %>%
  group_by(hotel) %>%
  summarise(reservas = n(),
            noches_totales = sum(noches),
            media_noches = round(mean(noches), 1),
            mediana_noches = median(noches))

# P6b. Duración mediana por mes de llegada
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

# P6c. Habitaciones ocupadas cada noche
# uncount() repite cada reserva tantas veces como noches tiene: una fila por noche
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
  facet_wrap(~ hotel, ncol = 1) +                 # escala Y común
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
# P6d. ¿Cuántas noches dura cada estancia? Reparto completo por hotel
# La mediana (P6b) esconde que el Resort tiene DOS tipos de cliente:
# escapadas de 1-2 noches y paquetes de una semana (7 noches).
# Uso % dentro de cada hotel porque el City tiene muchas más reservas.
# Agrupo 8 o más noches en una sola barra para que la cola no ocupe todo el eje.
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
# P6e. Resort: ¿quién reserva 1, 2 o 7 noches? (candidato a insight)
# Comparo los perfiles de cada duración en reservas no canceladas del Resort.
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
# Hipótesis de Rodrigo: las de 2 noches se reparten por todo el año y las de
# 7 noches se concentran en verano.
# Cada línea suma 100 %: muestra CUÁNDO llega cada tipo de estancia, no cuántas.
# ------------------------------------------------------------------------------
epoca <- resort %>%
  filter(duracion %in% c("1 noche", "2 noches", "7 noches")) %>%
  count(duracion, mes) %>%
  group_by(duracion) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

g <- ggplot(epoca, aes(x = mes, y = pct, colour = duracion, group = duracion)) +
  annotate("rect", xmin = 5.5, xmax = 9.5, ymin = -Inf, ymax = Inf,
           fill = "#F2E6C9", alpha = 0.5) +                     # junio a septiembre
  annotate("text", x = 7.5, y = 17.5, label = "verano", colour = "grey40", size = 3.5) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("1 noche" = "#9E9E9E",
                                 "2 noches" = "#8FB9DC",
                                 "7 noches" = "#0B3C6E")) +
  scale_x_discrete() +                    # necesario: el rectángulo usa posiciones numéricas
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
# P7. Escena 2 del storyboard: precio mediano por noche del Resort por mes
# (reservas no canceladas). Comprueba la tensión: llegadas planas, precio que sube.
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

# ==============================================================================
# 8. DATOS PARA LA PÁGINA DEL STORYTELLING (escenas 1 a 7)
# Todo con reservas NO canceladas del Resort (tabla efect de P6).
# Al final se exporta un único JSON que leerá la página HTML (Plotly.js).
# Paquete nuevo (solo la primera vez): install.packages("jsonlite")
# ==============================================================================
library(jsonlite)

res <- efect %>%
  filter(hotel == "Resort Hotel") %>%
  mutate(country = as.character(country),
         noches14 = pmin(noches, 14),                    # deslizador 1 a 14 (14 = 14 o más)
         grupo = case_when(noches == 1 ~ "1",
                           noches == 2 ~ "2",
                           noches <= 6 ~ "3-6",
                           noches == 7 ~ "7",
                           TRUE ~ "8+"),
         grupo = factor(grupo, levels = c("1", "2", "3-6", "7", "8+")),
         origen = case_when(country == "PRT" ~ "Portugal",
                            country %in% c("GBR", "IRL") ~ "Reino Unido e Irlanda",
                            TRUE ~ "Resto"),
         verano = month(dia) %in% 6:9)

# Escena 1. Llegadas por semana (sin la primera y la última semana, incompletas)
e1 <- res %>%
  mutate(semana = floor_date(dia, unit = "week", week_start = 1)) %>%
  count(semana, name = "llegadas") %>%
  filter(semana > min(semana), semana < max(semana))

# Escena 2. Precio mediano por mes
e2 <- res %>%
  group_by(mes) %>%
  summarise(precio = median(adr), reservas = n(), .groups = "drop")

# Escena 3. Reparto de estancias por noches (1 a 14+)
e3 <- res %>%
  count(noches14, name = "reservas") %>%
  mutate(pct = reservas / sum(reservas) * 100)

# Escena 4. Perfil para cada valor del deslizador (1 a 14+ noches)
e4 <- res %>%
  group_by(noches14) %>%
  summarise(reservas = n(),
            pct_portugal = mean(origen == "Portugal") * 100,
            pct_gbr_irl = mean(origen == "Reino Unido e Irlanda") * 100,
            pct_verano = mean(verano) * 100,
            pct_repetidos = mean(is_repeated_guest) * 100,
            antelacion_mediana = median(lead_time),
            precio_mediano = median(adr),
            .groups = "drop")
print(e4, n = Inf, width = Inf)

# Escena 5. Origen por duración (barras al 100 %)
e5 <- res %>%
  count(noches14, origen) %>%
  group_by(noches14) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

# Escena 6. Antelación por grupo de duración (valores sueltos para el violín)
e6 <- res %>% select(grupo, lead_time)
e6 %>% group_by(grupo) %>%
  summarise(mediana = median(lead_time), pct_mas_90 = mean(lead_time > 90) * 100)

# Escena 7. Mapa de calor grupo de duración x mes (cada fila suma 100 %)
e7 <- res %>%
  count(grupo, mes) %>%
  group_by(grupo) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

# Exportar todo a un JSON para la página
datos_web <- list(
  fuente = "Antonio, Almeida y Nunes (2019). Reservas no canceladas del Resort Hotel, jul-2015 a ago-2017.",
  e1_llegadas_semana = e1 %>% mutate(semana = as.character(semana)),
  e2_precio_mes = e2 %>% mutate(mes = as.character(mes)),
  e3_noches = e3,
  e4_perfil = e4,
  e5_origen = e5,
  e6_antelacion = e6 %>% mutate(grupo = as.character(grupo)),
  e7_calor = e7 %>% mutate(grupo = as.character(grupo), mes = as.character(mes))
)
write_json(datos_web, "datos_storytelling.json", dataframe = "rows",
           digits = 2, auto_unbox = TRUE, pretty = FALSE)
cat("Guardado datos_storytelling.json en", getwd(), "\n")
