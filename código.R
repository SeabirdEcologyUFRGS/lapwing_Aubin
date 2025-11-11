# ===== Pacotes =====
pkgs <- c("readr","dplyr","stringr","forcats","sf","ggplot2","ggspatial")
ins <- pkgs[!pkgs %in% installed.packages()[,1]]
if(length(ins)) install.packages(ins, dependencies = TRUE)
lapply(pkgs, library, character.only = TRUE)

# ===== Ler dados (sep=';') =====
arq <- "distrib_qq.csv"
df <- readr::read_delim(arq, delim = ",",
                        locale = readr::locale(encoding = "Latin1", decimal_mark = "."),
                        show_col_types = FALSE, trim_ws = TRUE)


# nomes em minúsculas e sem espaços
names(df) <- names(df) |> stringr::str_to_lower() |> stringr::str_replace_all("\\s+","_")

# padronizar colunas chave:
if ("lat" %in% names(df))  names(df)[names(df)=="lat"]  <- "latitude"
if ("long" %in% names(df)) names(df)[names(df)=="long"] <- "longitude"
stopifnot(all(c("latitude","longitude","mes") %in% names(df)))

# tratar tipos
df <- df |>
  mutate(
    latitude  = as.numeric(latitude),
    longitude = as.numeric(longitude),
    mes = stringr::str_to_lower(mes) |> stringr::str_trim()
  ) |>
  filter(!is.na(latitude), !is.na(longitude))

# ordem de meses (pt)
mes_levels <- c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez")
df$mes <- factor(df$mes, levels = mes_levels, ordered = TRUE)

# ===== sf + projeção em METROS (para escala/norte corretos) =====
pts_wgs  <- st_as_sf(df, coords = c("longitude","latitude"), crs = 4326)
pts_utm  <- st_transform(pts_wgs, 31982)  # SIRGAS 2000 / UTM 22S (metros)
df_utm   <- cbind(df, st_coordinates(pts_utm)) # X,Y em metros

# ===== Função simples p/ mapa (PNG) =====
dir.create("saidas", showWarnings = FALSE)

plot_mapa_png <- function(dat, titulo, arquivo_png, adjust_bw = 0.9) {
  # dat precisa ter colunas X,Y em metros
  p <- ggplot(dat, aes(X, Y)) +
    # Heatmap forte: ajustar 'adjust' (maior = mais suave/espalhado)
    stat_density_2d_filled(contour_var = "ndensity", adjust = adjust_bw, bins = 12, alpha = 0.9) +
    scale_fill_viridis_d(name = "Densidade", direction = -1) +
    geom_point(size = 1.2, color = "red", alpha = 0.8) +
    coord_fixed() +
    theme_void(base_size = 12) +
    labs(title = titulo) +
    ggspatial::annotation_scale(location = "bl", width_hint = 0.25, text_cex = 0.8, line_width = 0.7) +
    ggspatial::annotation_north_arrow(location = "tr", style = north_arrow_fancy_orienteering,
                                      height = unit(1.2, "cm"), width = unit(1.2, "cm"))
  ggsave(arquivo_png, p, width = 10, height = 7, dpi = 200)
}

# ===== Mapa GLOBAL =====
plot_mapa_png(df_utm, "Ninhos de quero-quero — Imbé (global)", "saidas/mapa_global.png", adjust_bw = 1.0)

# ===== Mapas por MÊS =====
meses_presentes <- levels(df$mes)[levels(df$mes) %in% unique(df$mes)]
for (m in meses_presentes) {
  d <- df_utm[df$mes == m, ]
  if (nrow(d) == 0) next
  plot_mapa_png(d, paste0("Ninhos de quero-quero — ", m), sprintf("saidas/mapa_%s.png", m), adjust_bw = 0.9)
}

# ===== Gráficos de BARRAS =====
dir.create("saidas/barras", showWarnings = FALSE)

barplot_simple <- function(dat, col, titulo, arq) {
  p <- ggplot(dat, aes(x = .data[[col]])) +
    geom_bar() +
    labs(x = col, y = "Ninhos", title = titulo) +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 0, hjust = 1))
  ggsave(arq, p, width = 8, height = 4.5, dpi = 150)
}

if ("pavimento" %in% names(df)) {
  barplot_simple(df, "pavimento", "Ninhos por Pavimento", "saidas/barras/pavimento.png")
}
if ("pontuacao_bruta" %in% names(df)) {
  # se numérica, ótimo; se não, mantém como está
  suppressWarnings(df$pontuacao_bruta <- as.numeric(df$pontuacao_bruta))
  barplot_simple(df, "pontuacao_bruta", "Ninhos por Pontuação Bruta", "saidas/barras/pontuacao_bruta.png")
}
if ("trafego" %in% names(df)) {
  barplot_simple(df, "trafego", "Ninhos por Tráfego", "saidas/barras/trafego.png")
}

# ==== MAPA ÚNICO com camadas por mês (liga/desliga) ====

base_tiles <- function(m) {
  m %>%
    addProviderTiles(providers$OpenStreetMap, group = "OpenStreetMap") %>%
    addProviderTiles(providers$Esri.WorldImagery, group = "ESRI Satélite") %>%
    addProviderTiles(providers$CartoDB.Positron, group = "CartoDB Claro")
}
map_camadas <- leaflet() %>% base_tiles()

# Parâmetros do HEATMAP (ajuste à vontade)
heat_params <- list(
  radius     = 45,   # maior = manchas mais fortes/amplas
  blur       = 15,   # menor = mais definido
  minOpacity = 0.5,  # eleve para aparecer mais
  max        = 1
)

for (m in meses_presentes) {
  d <- df[df$mes == m, ]
  if (nrow(d) == 0) next
  
  # Label seguro: se existir coluna 'rua', inclui; caso contrário, mostra só o mês
  if ("rua" %in% names(d)) {
    lbl <- ~paste0("Rua: ", rua, "<br>Mês: ", as.character(m))
  } else {
    lbl <- ~paste0("Mês: ", as.character(m))
  }
  
  map_camadas <- map_camadas %>%
    leaflet.extras::addHeatmap(
      data = d,
      lng = ~longitude, lat = ~latitude,
      radius = heat_params$radius,
      blur = heat_params$blur,
      minOpacity = heat_params$minOpacity,
      max = heat_params$max,
      group = paste("Heatmap", m)
    ) %>%
    addCircleMarkers(
      data = d,
      lng = ~longitude, lat = ~latitude,
      radius = 4, stroke = TRUE, weight = 1,
      fillOpacity = 0.85, color = "#756BB1",
      label = lbl,
      group = paste("Pontos", m)
    )
}

# Gerar lista de grupos de camadas
overlay_groups <- c(paste("Heatmap", meses_presentes),
                    paste("Pontos", meses_presentes))

# Define o centro do mapa (média das coordenadas)
center_lng <- mean(df$longitude, na.rm = TRUE)
center_lat <- mean(df$latitude,  na.rm = TRUE)

# "N" simples de norte (controle HTML)
north_control <- htmltools::HTML(
  "<div style='font-size:18px;font-weight:700;background:rgba(255,255,255,0.85);
   padding:4px 8px;border-radius:6px;'>N</div>"
)

# Adiciona barra de escala, norte e controle de camadas
map_camadas <- map_camadas %>%
  addScaleBar(position = "bottomleft") %>%
  addControl(north_control, position = "topright") %>%
  addLayersControl(
    baseGroups = c("OpenStreetMap", "ESRI Satélite", "CartoDB Claro"),
    overlayGroups = overlay_groups,
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  setView(lng = center_lng, lat = center_lat, zoom = 14)

# criar a pasta (inclusive subpastas) se não existir
dir.create("saidas_leaflet", showWarnings = FALSE, recursive = TRUE)

# agora salvar o HTML
htmlwidgets::saveWidget(
  map_camadas,
  file = "saidas_leaflet/mapa_interativo_por_mes.html",
  selfcontained = TRUE
)

# (opcional) abrir no navegador
browseURL("saidas_leaflet/mapa_interativo_por_mes.html")

#########################################################
################ SUCESSO REPRODUTIVO ####################
#########################################################


## ===== Pacotes =====
libs <- c("readr","dplyr","stringr","forcats","ggplot2","leaflet","leaflet.extras","htmlwidgets")
invisible(lapply(libs, function(x){ if(!requireNamespace(x, quietly=TRUE)) install.packages(x) ; library(x, character.only=TRUE) }))

## ===== Leitura e padronização =====
df <- readr::read_delim("suc_rep.csv", delim = ";", locale = readr::locale(decimal_mark = ".", encoding = "UTF-8"), show_col_types = FALSE)
df <- df[ , -c(10:16)]
names(df) <- names(df) |>
  stringr::str_trim() |>
  stringr::str_to_lower() |>
  stringr::str_replace_all("\\s+","_")

## helper para detectar coluna por padrões
pick_col <- function(nms, pats) {
  hits <- nms[sapply(pats, function(p) any(grepl(p, nms)))]
  if (length(hits)) nms[grepl(paste(pats, collapse="|"), nms)][1] else NA_character_
}

nms <- names(df)

# coordenadas
col_lat <- pick_col(nms, c("^lat$", "latitude"))
col_lon <- pick_col(nms, c("^lon$","^long$","longitude"))

# pavimento / tráfego
col_pav <- pick_col(nms, c("pavimento","piso","substrato"))
col_trf <- pick_col(nms, c("^traf","tráf","trafego"))

# ovos, eclosão, filhotes/voo
col_ovos <- pick_col(nms, c("^ovos$","n_ovos","ovos"))
col_ecl  <- pick_col(nms, c("sucesso_ecl","eclod","eclos","hatch"))
col_rep  <- pick_col(nms, c("sucesso_rep","voou","fledge","voo","emanc"))

# se sucesso_ecl/rep não existirem, tenta construir:
if (is.na(col_ecl) && !is.na(col_ovos)) {
  col_ecl_counts <- pick_col(nms, c("eclodidos","ovos_eclodidos","n_eclod"))
  if (!is.na(col_ecl_counts)) {
    df$sucesso_ecl <- as.integer(replace_na(df[[col_ecl_counts]] > 0, FALSE))
    col_ecl <- "sucesso_ecl"
  }
}
if (is.na(col_rep)) {
  col_filhos <- pick_col(nms, c("filhotes","filhotes_voaram","n_filhotes","fledglings"))
  if (!is.na(col_filhos)) {
    df$sucesso_rep <- as.integer(replace_na(df[[col_filhos]] > 0, FALSE))
    col_rep <- "sucesso_rep"
  }
}

# garante tipos
if (!is.na(col_pav)) {
  df[[col_pav]] <- df[[col_pav]] |> stringr::str_to_lower() |> stringr::str_trim()
  # normaliza chão batido exatamente assim (minúsculo e com acento)
  df[[col_pav]] <- dplyr::recode(df[[col_pav]],
                                 "chao batido" = "chão batido",
                                 "chão batido" = "chão batido",
                                 "chão batido " = "chão batido",
                                 "chão  batido" = "chão batido"
  )
  df[[col_pav]] <- factor(df[[col_pav]])
}
if (!is.na(col_trf)) {
  # trate tráfego como fator ordenado se fizer sentido (1<2<3<4<5)
  if (all(df[[col_trf]] %in% as.character(1:5))) {
    df[[col_trf]] <- factor(df[[col_trf]], levels = as.character(1:5), ordered = TRUE)
  } else {
    df[[col_trf]] <- factor(df[[col_trf]])
  }
}
if (!is.na(col_ecl)) df[[col_ecl]] <- as.integer(df[[col_ecl]])
if (!is.na(col_rep)) df[[col_rep]] <- as.integer(df[[col_rep]])
if (!is.na(col_ovos)) df[[col_ovos]] <- suppressWarnings(as.numeric(df[[col_ovos]]))

## ===== Métricas globais =====
pct <- function(x) round(mean(x, na.rm=TRUE)*100, 1)

resumo_global <- list(
  pct_sucesso_eclosao     = if (!is.na(col_ecl)) pct(df[[col_ecl]]) else NA_real_,
  pct_sucesso_reprodutivo = if (!is.na(col_rep)) pct(df[[col_rep]]) else NA_real_,
  media_filhotes_por_ninho = {
    col_filhos <- pick_col(names(df), c("jovens","filhotes_voaram","n_filhotes","fledglings"))
    if (!is.na(col_filhos)) round(mean(df[[col_filhos]], na.rm=TRUE), 2) else NA_real_
  }
)
print(resumo_global)

## ===== Tabelas por pavimento e por tráfego =====
tab_pav <- if(!is.na(col_pav) && !is.na(col_rep)) {
  df |>
    dplyr::group_by(.data[[col_pav]]) |>
    dplyr::summarise(
      n = dplyr::n(),
      sucesso_rep_pct = pct(.data[[col_rep]]),
      sucesso_ecl_pct = if(!is.na(col_ecl)) pct(.data[[col_ecl]]) else NA_real_
    ) |>
    dplyr::arrange(desc(sucesso_rep_pct))
} else NULL

tab_trf <- if(!is.na(col_trf) && !is.na(col_rep)) {
  df |>
    dplyr::group_by(.data[[col_trf]]) |>
    dplyr::summarise(
      n = dplyr::n(),
      sucesso_rep_pct = pct(.data[[col_rep]]),
      sucesso_ecl_pct = if(!is.na(col_ecl)) pct(.data[[col_ecl]]) else NA_real_
    )
} else NULL

print(tab_pav); print(tab_trf)

if(!is.null(tab_pav)) readr::write_csv(tab_pav, "tab_pav.csv")
if(!is.null(tab_trf)) readr::write_csv(tab_trf, "tab_trf.csv")

# confirmar caminho onde foram salvas
getwd()

## ===== Gráficos (barras) =====
if(!is.null(tab_pav)) {
  ggplot(tab_pav, aes(x = .data[[col_pav]], y = sucesso_rep_pct)) +
    geom_col(color = "black", width = 0.6, fill = "#5DADE2") +  # largura + cor opcional
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +  # eixo até 100%
    labs(x = "pavimento",
         y = "% sucesso reprodutivo",
         title = "") +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

if(!is.null(tab_trf)) {
  ggplot(tab_trf, aes(x = .data[[col_trf]], y = sucesso_rep_pct)) +
    geom_col(color = "black", width = 0.6, fill = "black") +  # largura + cor opcional
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +  # eixo até 100%
    labs(x = "tráfego",
         y = "% sucesso reprodutivo",
         title = "") +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

if(!is.null(tab_pav)) {
  ggplot(tab_pav, aes(x = .data[[col_pav]], y = sucesso_ecl_pct)) +
    geom_col(color = "black", width = 0.6, fill = "#5DADE2") +  # largura + cor opcional
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +  # eixo até 100%
    labs(x = "pavimento",
         y = "% sucesso eclosão",
         title = "") +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

if(!is.null(tab_trf)) {
  ggplot(tab_trf, aes(x = .data[[col_trf]], y = sucesso_ecl_pct)) +
    geom_col(color = "black", width = 0.6, fill = "black") +  # largura + cor opcional
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +  # eixo até 100%
    labs(x = "tráfego",
         y = "% sucesso eclosão",
         title = "") +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

## ===== Mapas: sucesso vs insucesso =====
library(dplyr)
library(leaflet)
library(leaflet.extras)
library(htmlwidgets)
library(htmltools)

make_success_map <- function(dat, lat_col, lon_col, sucesso_col, titulo, html_file) {
  stopifnot(all(c(lat_col, lon_col, sucesso_col) %in% names(dat)))
  
  # filtra linhas válidas e cria colunas auxiliares para usar no leaflet
  d <- dat %>%
    dplyr::filter(!is.na(.data[[lat_col]]), !is.na(.data[[lon_col]])) %>%
    dplyr::mutate(
      ..lat = as.numeric(.data[[lat_col]]),
      ..lng = as.numeric(.data[[lon_col]]),
      ..suc = as.integer(.data[[sucesso_col]])
    )
  
  pal <- leaflet::colorFactor(c("#2E7D32", "#C62828"), levels = c(1, 0), ordered = TRUE) # verde=sucesso, vermelho=insucesso
  center_lng <- mean(d$..lng, na.rm = TRUE)
  center_lat <- mean(d$..lat, na.rm = TRUE)
  
  north_html <- htmltools::HTML(
    "<div style='background:rgba(255,255,255,0.85);padding:3px 6px;border-radius:6px;
                 font-weight:700;'>↑ N</div>"
  )
  
  m <- leaflet(d) %>%
    addProviderTiles(providers$CartoDB.Positron, group = "CartoDB Claro") %>%
    addProviderTiles(providers$OpenStreetMap, group = "OSM") %>%
    addCircleMarkers(
      lng = ~..lng, lat = ~..lat,
      radius = 5, stroke = TRUE, weight = 1,
      color = ~pal(..suc), fillOpacity = 0.85,
      label = ~paste0("Sucesso: ", ifelse(..suc == 1, "Sim", "Não"))
    ) %>%
    addLegend(
      position = "bottomright", pal = pal, values = ~..suc,
      title = "Sucesso",
      labFormat = labelFormat(transform = function(x) ifelse(x == 1, "Sim", "Não"))
    ) %>%
    addScaleBar(position = "bottomright") %>%
    addControl(north_html, position = "bottomright") %>%
    setView(lng = center_lng, lat = center_lat, zoom = 15.7) %>%
    addLayersControl(
      baseGroups = c("CartoDB Claro", "OSM"),
      options = layersControlOptions(collapsed = FALSE)
    )
  
  htmlwidgets::saveWidget(m, file = html_file, selfcontained = TRUE)
  invisible(m)
}

# Exemplos de uso (só rodam se as colunas existirem):
if (!is.na(col_rep) && !is.na(col_lat) && !is.na(col_lon)) {
  make_success_map(df, col_lat, col_lon, col_rep, "Sucesso reprodutivo", "mapa_sucesso_reprodutivo.html")
}
if (!is.na(col_ecl) && !is.na(col_lat) && !is.na(col_lon)) {
  make_success_map(df, col_lat, col_lon, col_ecl, "Sucesso de eclosão", "mapa_sucesso_eclosao.html")
}

################################################################
########## CÁLCULO DOS TERRITÓRIOS #############################
################################################################

# ===== Ler dados (sep=';') =====
arq <- "pres_aus_nov.csv"
df <- readr::read_delim(arq, delim = ";",
                        locale = readr::locale(encoding = "Latin1", decimal_mark = "."),
                        show_col_types = FALSE, trim_ws = TRUE)


# nomes em minúsculas e sem espaços
names(df) <- names(df) |> stringr::str_to_lower() |> stringr::str_replace_all("\\s+","_")

# padronizar colunas chave:
if ("lat" %in% names(df))  names(df)[names(df)=="lat"]  <- "latitude"
if ("long" %in% names(df)) names(df)[names(df)=="long"] <- "longitude"
stopifnot(all(c("latitude","longitude","mes") %in% names(df)))

# pacotes
libs <- c("dplyr","sf","leaflet","htmlwidgets")
invisible(lapply(libs, function(x) if(!requireNamespace(x, quietly=TRUE)) install.packages(x)))
lapply(libs, library, character.only = TRUE)

# ===== 1) Filtrar só presenças e preparar SF em METROS =====
# Supondo seu data.frame 'df' já carregado e com colunas 'latitude','longitude','ninho' e, se quiser, 'mes'
df_ninhos <- df |>
  dplyr::filter(!is.na(latitude), !is.na(longitude), ninho == 1)

pts_wgs <- sf::st_as_sf(df_ninhos, coords = c("longitude","latitude"), crs = 4326)
pts_utm <- sf::st_transform(pts_wgs, 31982)  # SIRGAS 2000 / UTM 22S (m)

# ===== 2) Função para calcular raio = média(k-NN)/2 =====
calc_raio_knn <- function(pts_sf, k = 3) {
  # coordenadas em matriz (m)
  xy <- sf::st_coordinates(pts_sf)
  n  <- nrow(xy)
  
  # matriz completa de distâncias (para n ~ 200 é tranquilo)
  D <- as.matrix(dist(xy))  # euclidiana em metros
  diag(D) <- Inf            # ignora a própria observação
  
  # pega as k menores por linha
  ord <- t(apply(D, 1, order))
  # distâncias dos k vizinhos mais próximos
  dists_k <- sapply(1:n, function(i) D[i, ord[i, 1:k]])
  if (is.vector(dists_k)) dists_k <- matrix(dists_k, ncol = k)
  
  # raio = média/2
  raio_m <- rowMeans(t(dists_k), na.rm = TRUE) / 2
  raio_m
}

# Se quiser estratificar por mês (recomendável), use group_split:
# results_list <- df_ninhos |>
#   dplyr::group_by(mes) |>
#   dplyr::group_split() |>
#   lapply(function(g) {
#     pts <- st_as_sf(g, coords = c("longitude","latitude"), crs = 4326) |> st_transform(31982)
#     r  <- calc_raio_knn(pts, k = 3)
#     pts$raio_m <- r
#     pts$buffer <- st_buffer(pts, r)
#     pts
#   })
# pts_out <- do.call(rbind, results_list)

# Sem estratificar (um único conjunto):
raios_m <- calc_raio_knn(pts_utm, k = 3)
pts_utm$raio_m <- raios_m
pts_utm$buffer <- sf::st_buffer(pts_utm, raios_m)

# ===== 3) Exportar tabela e (opcional) shapefile/GeoPackage =====

coords84 <- sf::st_coordinates(sf::st_transform(pts_utm, 4326))

tabela_raios <- pts_utm |>
  dplyr::mutate(
    longitude = coords84[, 1],
    latitude  = coords84[, 2]
  ) |>
  sf::st_drop_geometry() |>                                  # remove geometria ativa
  dplyr::select(                                             # remove QUALQUER sfc/lista remanescente
    -dplyr::where(~ inherits(.x, "sfc")),
    -dplyr::where(is.list)
  ) |>
  dplyr::relocate(longitude, latitude, .before = 1)

readr::write_csv(tabela_raios, "raios_territorio_k3.csv")

# buffers em arquivo (opcional):
# sf::st_write(pts_utm["buffer"], "buffers_raio_k3.gpkg", delete_dsn = TRUE)

# ===== 4) Mapa rápido no leaflet (opcional) =====

# 1) Objetos em WGS84 (para os PONTOS)
pts_utm$buffer <- sf::st_buffer(sf::st_geometry(pts_utm), dist = pts_utm$raio_m)

# agora sim, transformar e gerar o mapa
sf::st_geometry(pts_utm) <- "geometry"  # garante geometria padrão (ponto)
buf_wgs <- pts_utm
sf::st_geometry(buf_wgs) <- buf_wgs$buffer  # define buffer como geometria ativa
buf_wgs$buffer <- NULL                      # remove coluna duplicada
buf_wgs <- sf::st_transform(buf_wgs, 4326)

# ===== Mapa no leaflet =====
pts_wgs <- sf::st_transform(pts_utm, 4326)

m <- leaflet() |>
  addProviderTiles(providers$CartoDB.Positron) |>
  addPolygons(
    data = buf_wgs,
    color = "#2C7BB6", weight = 1, fillOpacity = 0.25,
    label = ~paste0("Raio: ", round(raio_m, 0), " m")
  ) |>
  addCircleMarkers(
    data = pts_wgs,
    radius = 4, color = "#D7191C",
    label = ~paste0("Raio: ", round(raio_m, 0), " m")
  ) |>
  addScaleBar(position = "bottomleft")

htmlwidgets::saveWidget(m, "territorios_k3.html", selfcontained = TRUE)


# === métricas de tamanho de território (em METROS / m²) ===
pts_utm$area_m2 <- as.numeric(sf::st_area(pts_utm$buffer))
pts_utm$diam_m  <- 2 * pts_utm$raio_m

# resumo geral
resumo_tamanho <- dplyr::summarise(
  dplyr::as_tibble(pts_utm),
  n_ninhos     = dplyr::n(),
  raio_m_mean  = round(mean(raio_m, na.rm = TRUE), 1),
  raio_m_sd    = round(sd(raio_m, na.rm = TRUE), 1),
  raio_m_med   = round(stats::median(raio_m, na.rm = TRUE), 1),
  area_m2_mean = round(mean(area_m2, na.rm = TRUE), 0),
  area_m2_sd   = round(sd(area_m2, na.rm = TRUE), 0),
  area_m2_med  = round(stats::median(area_m2, na.rm = TRUE), 0)
)
print(resumo_tamanho)

# (opcional) por pavimento / tráfego
tab_raio_pav <- if (exists("col_pav") && !is.na(col_pav)) {
  pts_utm |>
    dplyr::as_tibble() |>
    dplyr::group_by(.data[[col_pav]]) |>
    dplyr::summarise(
      n = dplyr::n(),
      raio_m_med   = round(stats::median(raio_m, na.rm = TRUE), 1),
      raio_m_mean  = round(mean(raio_m,   na.rm = TRUE), 1),
      area_m2_med  = round(stats::median(area_m2, na.rm = TRUE), 0),
      area_m2_mean = round(mean(area_m2,   na.rm = TRUE), 0),
      .groups = "drop"
    )
} else NULL

tab_raio_trf <- if (exists("col_trf") && !is.na(col_trf)) {
  pts_utm |>
    dplyr::as_tibble() |>
    dplyr::group_by(.data[[col_trf]]) |>
    dplyr::summarise(
      n = dplyr::n(),
      raio_m_med   = round(stats::median(raio_m, na.rm = TRUE), 1),
      raio_m_mean  = round(mean(raio_m,   na.rm = TRUE), 1),
      area_m2_med  = round(stats::median(area_m2, na.rm = TRUE), 0),
      area_m2_mean = round(mean(area_m2,   na.rm = TRUE), 0),
      .groups = "drop"
    )
} else NULL

# salve as tabelas
readr::write_csv(dplyr::as_tibble(pts_utm) |> dplyr::select(raio_m, diam_m, area_m2, dplyr::everything()),
                 "territorios_medidas_por_ninho.csv")
if (!is.null(tab_raio_pav)) readr::write_csv(tab_raio_pav, "territorios_resumo_por_pavimento.csv")
if (!is.null(tab_raio_trf)) readr::write_csv(tab_raio_trf, "territorios_resumo_por_trafego.csv")
