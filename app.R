## =============================================================================
## Painel de Monitoramento Clima e Saude -- Cabo Verde
## Sala de Situacao de Saude: eventos climaticos por ilha e concelho
## Versao 5 (dez/2026): niveis operacionais 0-3, visao nacional (TV),
## climatologia so ERA5, abas Sargaco, Vulnerabilidade e Clima e Saude.
## PACOTES:
##   install.packages(c("shiny","bslib","leaflet","DT","httr","jsonlite",
##                      "readr","tibble"))
## =============================================================================

required_pkgs <- c("shiny", "bslib", "leaflet", "DT", "httr", "jsonlite",
                   "readr", "tibble")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Pacotes ausentes: ", paste(missing_pkgs, collapse = ", "),
       ". Instale com: install.packages(c(",
       paste(sprintf('"%s"', missing_pkgs), collapse = ", "), "))")
}

library(shiny)
library(bslib)
library(leaflet)
library(DT)
library(httr)
library(jsonlite)
library(readr)
library(tibble)

try(Sys.setlocale("LC_TIME", "pt_BR.UTF-8"), silent = TRUE)

TZ_CV <- "Atlantic/Cape_Verde"
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

hoje_cv <- function() as.Date(format(Sys.time(), "%Y-%m-%d", tz = TZ_CV))

fmt_time <- function(t) {
  if (is.null(t) || length(t) == 0 || is.na(t)) return("—")
  format(t, "%d/%m/%Y %H:%M", tz = TZ_CV)
}

fmt_val <- function(x, digits = 1, suffix = "") {
  if (is.null(x) || length(x) == 0 || is.na(x) || !is.finite(x)) return("—")
  paste0(formatC(x, format = "f", digits = digits, decimal.mark = ","), suffix)
}

DIAS_SEMANA <- c("Dom", "Seg", "Ter", "Qua", "Qui", "Sex", "Sáb")
fmt_dia <- function(d) paste0(DIAS_SEMANA[as.POSIXlt(d)$wday + 1], " ", format(d, "%d/%m"))
## Icone e texto do tempo a partir do codigo WMO (weather_code do Open-Meteo)
icone_tempo <- function(cod, noite = FALSE) {
  if (is.null(cod) || length(cod) == 0 || !is.finite(cod)) return("—")
  if (cod == 0) { if (noite) "🌙" else "☀️" }
  else if (cod == 1) { if (noite) "🌙" else "🌤️" }
  else if (cod == 2) { if (noite) "☁️" else "⛅" }
  else if (cod == 3) "☁️"
  else if (cod %in% c(45, 48)) "🌫️"
  else if (cod %in% c(51, 53, 55, 56, 57, 80)) "🌦️"
  else if (cod %in% c(61, 63, 65, 66, 67, 81, 82)) "🌧️"
  else if (cod %in% c(95, 96, 99)) "⛈️"
  else "🌡️"
}
texto_tempo <- function(cod) {
  if (is.null(cod) || length(cod) == 0 || !is.finite(cod)) return("")
  if (cod == 0) "Céu limpo" else if (cod == 1) "Predomínio de sol" else if (cod == 2) "Parcialmente nublado"
  else if (cod == 3) "Nublado" else if (cod %in% c(45, 48)) "Nevoeiro"
  else if (cod %in% c(51, 53, 55, 56, 57)) "Garoa" else if (cod %in% c(61, 63, 65, 66, 67)) "Chuva"
  else if (cod %in% c(80, 81, 82)) "Aguaceiros" else if (cod %in% c(95, 96, 99)) "Trovoada" else ""
}
min_ok  <- function(x) { x <- x[is.finite(x)]; if (length(x)) min(x) else NA_real_ }
max_ok  <- function(x) { x <- x[is.finite(x)]; if (length(x)) max(x) else NA_real_ }
mean_ok <- function(x) { x <- x[is.finite(x)]; if (length(x)) mean(x) else NA_real_ }

## =============================================================================
## CONFIGURACAO DO METODO (valores provisorios, a validar)
## =============================================================================

## Impacto de referencia (I), escala 1-4: valor fixo por evento (maior consequencia plausivel).
## Valores provisorios, ate validacao com INMG, INSP e a Protecao Civil.
IMPACTO_REF <- c(calor = 4, umidade = 2, incendio = 4, ar = 3, chuva = 3, sargaco = 2)

## Criterio de vento da tempestade: rajada (TRUE) ou vento medio (FALSE). So informativo.
TEMPESTADE_USAR_RAJADA <- TRUE

UTCI_HORAS_MIN <- 3

## UTCI define o nivel do Calor? FALSE = so informativo.
## A escala do UTCI (Brode et al., 2012) e fisiologica e nao considera a aclimatacao;
## estudos em climas quentes acharam faixas de conforto mais altas (Hong Kong, Cuiaba,
## Singapura). Sem calibracao para Cabo Verde, o UTCI nao define o nivel ate validacao INMG/INSP.
UTCI_DEFINE_NIVEL <- FALSE

## EHF define o nivel do Calor? FALSE = so informativo.
## O EHF (Nairn e Fawcett, 2015) foi criado e validado com dados de saude na Australia;
## nao ha validacao para Cabo Verde. A referencia nacional (cliMAPAS-CV, INGT 2025) usa o WSDI.
EHF_DEFINE_NIVEL <- FALSE

## Raios provisorios para focos de calor (km): ate 10 km = nivel 1; ate 1 km = nivel 2.
RAIO_ALERTA_KM       <- 10
RAIO_CONTINGENCIA_KM <- 1

## =============================================================================
## Niveis operacionais 0-3 (documento da Sala usado so como base). O painel SUGERE o nivel
## a partir dos dados climaticos; a decisao operacional e da Sala de Situacao.
## Os identificadores internos (rotina/alerta/contingencia/calamidade) nao aparecem na tela.
## =============================================================================
NAVY  <- "#003366"
MUTED <- "#5B655F"
SEM_DADO <- "#8A938D"

LEVELS <- c("rotina", "alerta", "contingencia", "calamidade")
LEVEL_NUM   <- c(rotina = 0, alerta = 1, contingencia = 2, calamidade = 3)
LEVEL_LABEL <- c(rotina = "Nível 0", alerta = "Nível 1", contingencia = "Nível 2", calamidade = "Nível 3")
LEVEL_CURTO <- LEVEL_LABEL
LEVEL_DESC  <- c(rotina = "Sem sinal acima dos limiares: monitorização de rotina.",
                 alerta = "Evento em curso ou previsto no concelho (risco em evolução).",
                 contingencia = "Evento de maior intensidade no concelho.",
                 calamidade = "Evento extremo e persistente (em tempestade e focos de calor, só por decisão manual).")
LEVEL_COLOR <- c(rotina = "#2E7D32", alerta = "#FFD21F", contingencia = "#F28C1B", calamidade = "#C00000")
LEVEL_TXT   <- c(rotina = "#ffffff", alerta = "#4A3B00", contingencia = "#3D1A00", calamidade = "#ffffff")
NIVEIS_ATIVOS <- c("alerta", "contingencia", "calamidade")

## Possibilidade (P, escala 1-4) de cada nivel
SEVERITY_RANK <- c(rotina = 1, alerta = 2, contingencia = 3, calamidade = 4)

## Leituras manuais salvas na versao anterior (niveis 1-5) sao convertidas para 0-3
NIVEL_ANTIGO <- c(normalidade = "rotina", mobilizacao = "alerta", alerta = "alerta",
                  emergencia = "contingencia", crise = "calamidade")

valido_nivel <- function(l) !is.null(l) && length(l) == 1 && !is.na(l) && l %in% LEVELS
nivel_label <- function(l) if (valido_nivel(l)) LEVEL_LABEL[[l]] else "Sem leitura"
nivel_curto <- function(l) if (valido_nivel(l)) LEVEL_CURTO[[l]] else "Sem leitura"
nivel_cor   <- function(l) if (valido_nivel(l)) LEVEL_COLOR[[l]] else SEM_DADO
nivel_txt   <- function(l) if (valido_nivel(l)) LEVEL_TXT[[l]] else "#ffffff"

badge_nivel <- function(l) {
  tags$span(class = "badge-nivel",
            style = sprintf("background:%s;color:%s;", nivel_cor(l), nivel_txt(l)),
            nivel_label(l))
}

## Selo do evento: "Informativo" para evento so informativo que tem dado; senao, o nivel normal
badge_evento <- function(aid, l, resumo = "") {
  if (aid %in% EVENTOS_INFO && !valido_nivel(l) && !identical(resumo, "sem dado"))
    return(tags$span(class = "badge-nivel", style = "background:#475569;color:#ffffff;", "Informativo"))
  badge_nivel(l)
}

pior_nivel <- function(lvls) {
  lvls <- as.character(unlist(lvls, use.names = FALSE))
  lvls <- lvls[!is.na(lvls) & lvls %in% names(SEVERITY_RANK)]
  if (!length(lvls)) return(NA_character_)
  lvls[which.max(unname(SEVERITY_RANK[lvls]))]
}

## Categorias de risco da matriz 4 x 4 (NR = P x I, de 1 a 16).
## Cortes provisorios proporcionais ao maximo (como na matriz 5 x 5 anterior da equipe):
## Baixo 1-4 · Moderado 6-8 · Alto 9-12 · Muito alto 16.
RISCO_COR <- c("Baixo" = "#2E7D32", "Moderado" = "#FFD21F", "Alto" = "#F28C1B", "Muito alto" = "#C00000")
RISCO_TXT <- c("Baixo" = "#ffffff", "Moderado" = "#4A3B00", "Alto" = "#3D1A00", "Muito alto" = "#ffffff")
categoria_risco <- function(nr) {
  vapply(nr, function(x) {
    if (is.na(x)) NA_character_ else if (x <= 4) "Baixo" else if (x <= 8) "Moderado"
    else if (x <= 12) "Alto" else "Muito alto"
  }, character(1), USE.NAMES = FALSE)
}
risco_cor <- function(ct) if (is.null(ct) || is.na(ct)) SEM_DADO else RISCO_COR[[ct]]
risco_txt <- function(ct) if (is.null(ct) || is.na(ct)) "#ffffff" else RISCO_TXT[[ct]]

IMPACTO_LABEL <- c("Baixo", "Moderado", "Alto", "Muito alto")
POSSIB_LABEL  <- c("Nível 0", "Nível 1", "Nível 2", "Nível 3")

## =============================================================================
## Unidades
## =============================================================================
CONCELHOS <- tribble(
  ~id,               ~unidade,                      ~ilha,          ~lat,     ~lon,
  "ribeira_grande",  "Ribeira Grande",              "Santo Antão",  17.1833, -25.0667,
  "paul",            "Paul",                        "Santo Antão",  17.1500, -25.0222,
  "porto_novo",      "Porto Novo",                  "Santo Antão",  17.0200, -25.0630,
  "sao_vicente",     "São Vicente (Mindelo)",       "São Vicente",  16.8860, -24.9880,
  "ribeira_brava",   "Ribeira Brava",               "São Nicolau",  16.6150, -24.2990,
  "tarrafal_sn",     "Tarrafal de São Nicolau",     "São Nicolau",  16.5660, -24.3570,
  "sal",             "Sal (Espargos)",              "Sal",          16.7560, -22.9460,
  "boa_vista",       "Boa Vista (Sal Rei)",         "Boa Vista",    16.1760, -22.9170,
  "maio",            "Maio (Vila do Maio)",         "Maio",         15.1380, -23.2130,
  "praia",           "Praia",                       "Santiago",     14.9330, -23.5130,
  "rg_santiago",     "Ribeira Grande de Santiago",  "Santiago",     14.9150, -23.6050,
  "sao_domingos",    "São Domingos",                "Santiago",     15.0230, -23.5630,
  "sl_orgaos",       "São Lourenço dos Órgãos",     "Santiago",     15.0560, -23.5950,
  "santa_cruz",      "Santa Cruz (Pedra Badejo)",   "Santiago",     15.1370, -23.5330,
  "ss_mundo",        "São Salvador do Mundo",       "Santiago",     15.0830, -23.6330,
  "santa_catarina",  "Santa Catarina (Assomada)",   "Santiago",     15.1000, -23.6830,
  "sao_miguel",      "São Miguel",                  "Santiago",     15.1860, -23.5920,
  "tarrafal",        "Tarrafal",                    "Santiago",     15.2780, -23.7520,
  "sao_filipe",      "São Filipe",                  "Fogo",         14.8960, -24.4980,
  "sc_fogo",         "Santa Catarina do Fogo",      "Fogo",         14.8890, -24.2940,
  "mosteiros",       "Mosteiros",                   "Fogo",         15.0350, -24.3380,
  "brava",           "Brava (Nova Sintra)",         "Brava",        14.8710, -24.6960
)
CONCELHO_CHOICES <- setNames(CONCELHOS$id, CONCELHOS$unidade)
nome_unidade <- function(uid) CONCELHOS$unidade[match(uid, CONCELHOS$id)]
ILHAS_ORDEM <- unique(CONCELHOS$ilha)   ## Barlavento (norte) -> Sotavento (sul)
## Nome curto para o painel de TV (sem o que esta entre parenteses)
nome_curto <- function(uid) trimws(sub("\\s*\\(.*\\)$", "", nome_unidade(uid)))

## =============================================================================
## Eventos (6; umidade e sargaco sao so informativos)
## =============================================================================
AXES <- list(
  calor = list(id = "calor", icone = "🌡️", evento = "Calor extremo", curto = "Calor",
               fontes = "Open-Meteo (Tmáx, EHF, UTCI) · ERA5 1991–2020 · aviso INMG não integrado",
               regra = "Nível pela onda de calor, com percentis locais do concelho (ERA5, 1991–2020, janela de 5 dias): Tmáx > P90 por 2+ dias seguidos, ou onda prevista/em curso (Tmáx e Tmín > P90 por 3+ dias) = nível 1; Tmáx > P95 e Tmín > P90 por 3+ dias = nível 2; essa condição por 5+ dias = nível 3. Onda de calor segundo o WSDI (≥ 3 dias com Tmáx > P90 local), como no cliMAPAS-CV (INGT, 2025). EHF e UTCI só informativos (sem validação para Cabo Verde). Cortes entre níveis provisórios."),
  umidade = list(id = "umidade", icone = "💧", evento = "Baixa umidade", curto = "Umidade",
                 fontes = "Open-Meteo (UR mínima no concelho) · ERA5 1991–2020 (P10 local) · aviso INMG não integrado",
                 regra = "Só informativo: não define nível nem entra no risco. Mostra a UR mínima prevista e compara com o P10 local da UR mínima para a época (ERA5 1991–2020, janela de 5 dias, como nos índices do ETCCDI). Não há limiar de baixa umidade validado para Cabo Verde."),
  incendio = list(id = "incendio", icone = "🔥", evento = "Focos de calor", curto = "Focos",
                  fontes = "NASA FIRMS — satélites VIIRS (focos das últimas 24 h, sem duplicatas)",
                  regra = "Distância do foco mais próximo à sede do concelho (últimas 24 h): até 10 km = nível 1; até 1 km = nível 2. Nível 3 só por decisão manual. Raios provisórios."),
  ar = list(id = "ar", icone = "🌫️", evento = "Qualidade do ar", curto = "Ar",
            fontes = "CAMS/Copernicus via Open-Meteo (MP10 e MP2,5 modelados; inclui poeira do Saara) · sem estação de superfície integrada",
            regra = "Média de 24 h do CAMS. MP10 > 45 ou MP2,5 > 15 µg/m³ (diretriz diária da OMS, 2021) = nível 1; MP10 > 100 ou MP2,5 > 50 (meta intermediária 2 da OMS) = nível 2; MP10 > 150 ou MP2,5 > 75 (meta intermediária 1 da OMS) = nível 3. A ligação entre as metas da OMS e os níveis é escolha provisória do painel. Na bruma seca (outubro a março) o MP10 fica com frequência perto do limiar do nível 1."),
  chuva = list(id = "chuva", icone = "⛈️", evento = "Tempestade", curto = "Tempestade",
               fontes = "Open-Meteo (mm/h, mm/dia, vento no concelho) · aviso INMG não integrado",
               regra = "Chuva prevista no dia, no concelho: ≥ 20 mm = nível 1 (também quando previsto em até 3 dias); ≥ 50 mm = nível 2; nível 3 só por decisão manual. Limiares de dias de chuva intensa do ETCCDI/CLIMDEX (R20mm) e do CCKP/Banco Mundial (r50mm); a ligação com os níveis é provisória, a validar com o INMG. Chuva por hora e vento aparecem só como informação."),
  sargaco = list(id = "sargaco", icone = "🌿", evento = "Sargaço", curto = "Sargaço",
                 fontes = "Registro de encalhes da Sala de Situação · Copernicus Marine (índice de algas flutuantes por satélite, média semanal)",
                 regra = "Só informativo: não define nível nem entra no risco (não há limiar validado). Mostra se há encalhe registrado no concelho nos últimos 7 dias. A detecção por satélite está no mapa da aba Sargaço. A Sala pode definir o nível manualmente.")
)
AXIS_IDS   <- names(AXES)
## Eventos so informativos (sem limiar validado para Cabo Verde): nao definem nivel nem entram no risco
EVENTOS_INFO <- c("umidade", "sargaco")
AXIS_RISCO   <- setdiff(AXIS_IDS, EVENTOS_INFO)

## =============================================================================
## NASA FIRMS — focos de calor por satelite (cobertura global)
## =============================================================================
FIRMS_KEY <- Sys.getenv("FIRMS_KEY", "")   ## definida no .Renviron (nunca no codigo)
FIRMS_FONTES <- c("VIIRS_SNPP_NRT", "VIIRS_NOAA20_NRT", "VIIRS_NOAA21_NRT")
FIRMS_AREA <- "-25.6,14.6,-22.5,17.4"   ## oeste, sul, leste, norte: arquipelago de Cabo Verde

baixar_focos_firms <- function(fonte) {
  if (!nzchar(FIRMS_KEY)) stop("FIRMS_KEY não configurada (grave no .Renviron e reinicie o R).")
  url <- paste0("https://firms.modaps.eosdis.nasa.gov/api/area/csv/", FIRMS_KEY, "/", fonte, "/", FIRMS_AREA, "/2")
  txt <- httr::content(httr::GET(url, httr::timeout(30)), as = "text", encoding = "UTF-8")
  if (!grepl("^latitude", txt)) stop("FIRMS (", fonte, "): ", substr(txt, 1, 120))
  readr::read_csv(I(txt), show_col_types = FALSE, progress = FALSE)
}

haversine_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}

## Nivel pelos focos: ate 10 km = 1 Alerta; ate 1 km = 2 (raios provisorios). Nivel 3 so manual.
classificar_queimadas <- function(km, n1 = 0, n5 = 0, n10 = 0) {
  if (is.na(km) || !is.finite(km)) return("rotina")
  if (km <= RAIO_CONTINGENCIA_KM || n1 > 0) return("contingencia")
  if (km <= RAIO_ALERTA_KM || n10 > 0) return("alerta")
  "rotina"
}

obter_focos <- function(data_obs = hoje_cv()) {
  partes <- list(); erros <- character(0)
  for (fonte in FIRMS_FONTES) {
    b <- tryCatch(baixar_focos_firms(fonte), error = function(e) { erros <<- c(erros, conditionMessage(e)); NULL })
    if (!is.null(b)) partes[[fonte]] <- data.frame(
      lat = as.numeric(b$latitude), lon = as.numeric(b$longitude),
      dh = as.POSIXct(paste(b$acq_date, sprintf("%04d", as.integer(b$acq_time))), format = "%Y-%m-%d %H%M", tz = "UTC"))
  }
  if (!length(partes)) stop("NASA FIRMS indisponível: ", paste(erros, collapse = " | "))
  focos <- do.call(rbind, partes)
  focos <- focos[is.finite(focos$lat) & is.finite(focos$lon), , drop = FALSE]
  focos <- focos[is.na(focos$dh) | focos$dh >= Sys.time() - 24 * 3600, , drop = FALSE]
  ## remove a mesma deteccao vista por varios satelites (~100 m)
  focos <- focos[!duplicated(round(focos[, c("lat", "lon")], 3)), , drop = FALSE]
  out <- lapply(seq_len(nrow(CONCELHOS)), function(i) {
    u <- CONCELHOS[i, ]
    d <- if (nrow(focos)) haversine_km(u$lat, u$lon, focos$lat, focos$lon) else numeric(0)
    km <- if (length(d)) round(min(d), 2) else NA_real_
    n1 <- sum(d <= RAIO_CONTINGENCIA_KM); n5 <- sum(d <= 5); n10 <- sum(d <= RAIO_ALERTA_KM)
    data.frame(id = u$id, unidade = u$unidade, foco_mais_proximo_km = km,
               n_focos_1km = n1, n_focos_5km = n5, n_focos_10km = n10,
               nivel_automatico = classificar_queimadas(km, n1, n5, n10),
               data_observacao = data_obs, executado_em = as.POSIXct(Sys.time(), tz = TZ_CV),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

## =============================================================================
## Persistencia (sobreposicoes manuais e log)
## =============================================================================
READINGS_FILE <- "leituras_cabo_verde.rds"
LOG_FILE      <- "registro_cabo_verde.csv"

empty_log <- function() {
  data.frame(data_hora = character(0), unidade = character(0), indicador = character(0),
             origem = character(0), nivel = character(0), detalhe = character(0),
             stringsAsFactors = FALSE)
}
load_readings <- function() {
  if (file.exists(READINGS_FILE)) tryCatch(readRDS(READINGS_FILE), error = function(e) list()) else list()
}
load_log <- function() {
  if (!file.exists(LOG_FILE)) return(empty_log())
  tryCatch({
    x <- read.csv(LOG_FILE, stringsAsFactors = FALSE, encoding = "UTF-8",
                  colClasses = "character", check.names = FALSE)
    cols <- names(empty_log())
    for (nm in cols) if (!nm %in% names(x)) x[[nm]] <- ""
    x[, cols, drop = FALSE]
  }, error = function(e) empty_log())
}
save_readings <- function(r) tryCatch(saveRDS(r, READINGS_FILE), error = function(e) NULL)
save_log <- function(l) tryCatch(write.csv(l, LOG_FILE, row.names = FALSE, fileEncoding = "UTF-8"),
                                 error = function(e) NULL)

## Leituras antigas (v1-v3) que so tinham "level" nao viram sobreposicao.
## Sobreposicoes salvas com os niveis antigos (1-5) sao convertidas para 0-3.
get_modo <- function(readings, uid, aid) {
  r <- readings[[uid]][[aid]]
  m <- if (is.null(r)) "automatico" else (r$mode %||% "automatico")
  if (m %in% names(NIVEL_ANTIGO)) m <- NIVEL_ANTIGO[[m]]
  if (!m %in% c("automatico", LEVELS)) "automatico" else m
}
get_modo_data <- function(readings, uid, aid) readings[[uid]][[aid]]$updated
set_modo <- function(readings, uid, aid, modo) {
  if (is.null(readings[[uid]])) readings[[uid]] <- list()
  readings[[uid]][[aid]] <- list(mode = modo, updated = as.POSIXct(Sys.time(), tz = TZ_CV))
  readings
}

## =============================================================================
## Open-Meteo: previsao, qualidade do ar (CAMS) e climatologia por unidade
## =============================================================================
OM_FORECAST <- "https://api.open-meteo.com/v1/forecast"
OM_AIR      <- "https://air-quality-api.open-meteo.com/v1/air-quality"
OM_ARCHIVE  <- "https://archive-api.open-meteo.com/v1/archive"
CLIM_DIR    <- "cache_climatologia"

## Faz uma nova tentativa (apos 3 s) se a resposta vier quebrada (JSON invalido ou falha de conexao).
## Erro HTTP (ex.: 429, limite de uso) nao e repetido, para nao piorar o bloqueio.
om_get <- function(url, query, timeout_s = 30, tentativas = 2) {
  for (k in seq_len(tentativas)) {
    resp <- tryCatch(httr::GET(url, query = query, httr::timeout(timeout_s),
                               httr::user_agent("Painel-Cabo-Verde/4.0"), httr::config(ipresolve = 1)),
                     error = function(e) e)
    if (!inherits(resp, "error")) {
      st <- httr::status_code(resp)
      if (st >= 400 && st < 500) stop(url, ": HTTP ", st)   ## erro do pedido (ex.: 429, limite de uso): nao repete
      if (st == 200) {
        obj <- tryCatch(jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = TRUE),
                        error = function(e) NULL)
        if (!is.null(obj)) return(obj)
      }   ## erro do servidor (5xx) ou resposta quebrada: tenta de novo
    }
    if (k < tentativas) Sys.sleep(3)   ## espera antes de tentar de novo
  }
  stop(url, ": resposta inválida após ", tentativas, " tentativas")
}
nv <- function(x, n) if (is.null(x)) rep(NA_real_, n) else suppressWarnings(as.numeric(x))

fetch_previsao_unidade <- function(lat, lon) {
  obj <- om_get(OM_FORECAST, list(
    latitude = sprintf("%.5f", lat), longitude = sprintf("%.5f", lon),
    hourly = paste("temperature_2m", "relative_humidity_2m", "apparent_temperature", "precipitation",
                   "precipitation_probability", "wind_speed_10m", "wind_gusts_10m",
                   "shortwave_radiation", "diffuse_radiation", "direct_normal_irradiance",
                   "weather_code", sep = ","),
    daily = paste("temperature_2m_max", "temperature_2m_min", "precipitation_sum",
                  "precipitation_probability_max", "wind_gusts_10m_max", "uv_index_max",
                  "sunrise", "sunset", sep = ","),
    timezone = TZ_CV, wind_speed_unit = "kmh", past_days = 40, forecast_days = 7
  ))
  h <- obj$hourly; d <- obj$daily
  if (is.null(h$time) || is.null(d$time)) stop("Open-Meteo sem blocos hourly/daily.")
  nh <- length(h$time); nd <- length(d$time)
  ho <- data.frame(
    hora = as.POSIXct(h$time, format = "%Y-%m-%dT%H:%M", tz = TZ_CV),
    temp = nv(h$temperature_2m, nh), ur = nv(h$relative_humidity_2m, nh),
    sens = nv(h$apparent_temperature, nh), chuva = nv(h$precipitation, nh),
    prob = nv(h$precipitation_probability, nh), vento = nv(h$wind_speed_10m, nh),
    rajada = nv(h$wind_gusts_10m, nh), sw = nv(h$shortwave_radiation, nh),
    dif = nv(h$diffuse_radiation, nh), dni = nv(h$direct_normal_irradiance, nh),
    cod = nv(h$weather_code, nh)
  )
  ho$data <- as.Date(format(ho$hora, "%Y-%m-%d", tz = TZ_CV))
  ## UTCI com sol, hora a hora (radiacao do Open-Meteo e a media da hora anterior)
  elev <- elevacao_solar_graus(lat, lon, ho$hora - 30 * 60)
  ok <- is.finite(ho$temp) & is.finite(ho$ur) & is.finite(ho$vento) &
        is.finite(ho$sw) & is.finite(ho$dif) & is.finite(ho$dni)
  ho$utci <- NA_real_
  if (any(ok)) ho$utci[ok] <- calcular_utci_com_sol(ho$temp[ok], ho$ur[ok], ho$vento[ok],
                                                    ho$sw[ok], ho$dif[ok], ho$dni[ok], elev[ok])
  ## Indice de calor (NWS) hora a hora: so informativo
  ho$hi <- calcular_heat_index(ho$temp, ho$ur)
  di <- data.frame(
    data = as.Date(d$time), tmax = nv(d$temperature_2m_max, nd), tmin = nv(d$temperature_2m_min, nd),
    chuva_dia = nv(d$precipitation_sum, nd), prob = nv(d$precipitation_probability_max, nd),
    rajada_max = nv(d$wind_gusts_10m_max, nd), uv_max = nv(d$uv_index_max, nd),
    nascer = substr(as.character(d$sunrise %||% rep(NA, nd)), 12, 16),
    por = substr(as.character(d$sunset %||% rep(NA, nd)), 12, 16), stringsAsFactors = FALSE
  )
  agg <- do.call(rbind, lapply(split(ho, ho$data), function(x) data.frame(
    data = x$data[1], ur_min = min_ok(x$ur), ur_max = max_ok(x$ur), chuva_max_h = max_ok(x$chuva),
    vento_max = max_ok(x$vento),
    utci_max = if (sum(is.finite(x$utci)) >= 18) max_ok(x$utci) else NA_real_,
    utci_sust = if (sum(is.finite(x$utci)) >= 18)
      sort(x$utci[is.finite(x$utci)], decreasing = TRUE)[UTCI_HORAS_MIN] else NA_real_,
    hi_max = if (sum(is.finite(x$hi)) >= 18) max_ok(x$hi) else NA_real_)))
  di <- merge(di, agg, by = "data", all.x = TRUE)
  list(horario = ho, diario = di[order(di$data), ], coletado_em = as.POSIXct(Sys.time(), tz = TZ_CV))
}

fetch_cams_unidade <- function(lat, lon) {
  obj <- om_get(OM_AIR, list(latitude = sprintf("%.5f", lat), longitude = sprintf("%.5f", lon),
                             hourly = "pm10,pm2_5", timezone = TZ_CV, past_days = 1, forecast_days = 4))
  h <- obj$hourly; n <- length(h$time)
  hr <- data.frame(hora = as.POSIXct(h$time, format = "%Y-%m-%dT%H:%M", tz = TZ_CV),
                   pm10 = nv(h$pm10, n), pm25 = nv(h$pm2_5, n))
  hr$data <- as.Date(format(hr$hora, "%Y-%m-%d", tz = TZ_CV))
  ult <- hr[hr$hora <= Sys.time() & hr$hora > Sys.time() - 86400, ]
  list(diario = do.call(rbind, lapply(split(hr, hr$data), function(x)
         data.frame(data = x$data[1], pm10 = mean_ok(x$pm10), pm25 = mean_ok(x$pm25)))),
       media24 = list(pm10 = mean_ok(ult$pm10), pm25 = mean_ok(ult$pm25), n = sum(is.finite(ult$pm25))))
}

## Serie de EHF (Nairn e Fawcett, 2015):
## T3 = media dos dias i-2..i; T30 = media dos dias i-32..i-3;
## EHF = (T3 - T95) * max(1, T3 - T30). Temperatura media = (Tmax + Tmin) / 2.
calcular_ehf_serie <- function(tmean, t95) {
  if (length(tmean) < 34) return(rep(NA_real_, length(tmean)))
  m3  <- as.numeric(stats::filter(tmean, rep(1 / 3, 3), sides = 1))
  m30 <- as.numeric(stats::filter(tmean, rep(1 / 30, 30), sides = 1))
  m30_prev <- c(rep(NA_real_, 3), head(m30, -3))
  (m3 - t95) * pmax(1, m3 - m30_prev)
}

## =============================================================================
## Climatologia 1991-2020 por concelho: FONTE UNICA ERA5 (ECMWF, 0,25°), via Open-Meteo.
## O padrao do Open-Meteo ("best_match") mistura produtos ao longo do tempo (ERA5-Land,
## ERA5 e IFS); para series de varias decadas a documentacao recomenda um so produto.
## O ERA5-Land nao tem dado para Sal e Brava, por isso o painel usa ERA5 em todos.
## A mesma reanalise e usada pelo cliMAPAS-CV (INGT, 2025).
## Cache por concelho; o painel NAO baixa a serie longa durante o uso (evita o limite
## da API, HTTP 429): a migracao e feita uma vez no Console com migrar_climatologia_era5().
## =============================================================================
CLIM_MODELO <- "era5"
CLIM_JANELA <- 5   ## dias (± 2): janela dos percentis sazonais, como no ETCCDI

clima_e_era5 <- function(z) identical(z$modelo, CLIM_MODELO) && identical(as.numeric(z$janela_dias), CLIM_JANELA)

## Percentil sazonal local: para cada dia do ano, percentil numa janela de 5 dias (± 2),
## dando a volta no ano (31/dez fica vizinho de 1/jan).
pct_sazonal <- function(datas, v, prob, meia = (CLIM_JANELA - 1) / 2) {
  doy <- pmin(as.integer(format(datas, "%j")), 365)
  vapply(1:365, function(k) {
    dist <- pmin(abs(doy - k), 365 - abs(doy - k))
    as.numeric(quantile(v[dist <= meia], prob, na.rm = TRUE))
  }, numeric(1))
}

## baixar = FALSE: se ja existir um cache (mesmo antigo), usa o cache e nao baixa.
obter_climatologia <- function(uid, lat, lon, forcar = FALSE, baixar = TRUE) {
  dir.create(CLIM_DIR, showWarnings = FALSE)
  f <- file.path(CLIM_DIR, paste0("clima_", uid, ".rds"))
  z <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  ok_estrutura <- !is.null(z$p90_tmax) && !is.null(z$p95_tmax) && !is.null(z$serie)
  if (!forcar && ok_estrutura && (clima_e_era5(z) || !baixar)) return(z)
  obj <- om_get(OM_ARCHIVE, list(latitude = sprintf("%.5f", lat), longitude = sprintf("%.5f", lon),
                                 start_date = "1991-01-01", end_date = "2020-12-31",
                                 daily = "temperature_2m_max,temperature_2m_min", timezone = TZ_CV,
                                 models = CLIM_MODELO),
                timeout_s = 120)
  n <- length(obj$daily$time)
  d <- data.frame(data = as.Date(obj$daily$time), tmax = nv(obj$daily$temperature_2m_max, n),
                  tmin = nv(obj$daily$temperature_2m_min, n))
  if (sum(is.finite(d$tmax)) < 0.9 * n) stop("ERA5 com muitos dias faltando em ", uid)
  d$tmean <- (d$tmax + d$tmin) / 2
  t95 <- as.numeric(quantile(d$tmean, 0.95, na.rm = TRUE))
  ehf <- calcular_ehf_serie(d$tmean, t95)
  z <- list(
    normal_tmax = {
      tb <- tapply(d$tmax, as.integer(format(d$data, "%m")), mean_ok)
      setNames(as.numeric(tb), names(tb))
    },
    t95 = t95,
    ehf85 = as.numeric(quantile(ehf[is.finite(ehf) & ehf > 0], 0.85, na.rm = TRUE)),
    p90_tmax = pct_sazonal(d$data, d$tmax, 0.90),
    p90_tmin = pct_sazonal(d$data, d$tmin, 0.90),
    p95_tmax = pct_sazonal(d$data, d$tmax, 0.95),
    serie = d[, c("data", "tmax", "tmin")],
    periodo = "1991–2020", modelo = CLIM_MODELO, janela_dias = CLIM_JANELA,
    criado_em = Sys.time()
  )
  saveRDS(z, f)
  z
}

## Climatologia da umidade 1991-2020 (ERA5): P10 sazonal da UR minima diaria (janela de 5 dias).
obter_clima_ur <- function(uid, lat, lon, forcar = FALSE, baixar = TRUE) {
  dir.create(CLIM_DIR, showWarnings = FALSE)
  f <- file.path(CLIM_DIR, paste0("ur_", uid, ".rds"))
  z <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  if (!forcar && !is.null(z$p10_ur) && (clima_e_era5(z) || !baixar)) return(z)
  obj <- om_get(OM_ARCHIVE, list(latitude = sprintf("%.5f", lat), longitude = sprintf("%.5f", lon),
                                 start_date = "1991-01-01", end_date = "2020-12-31",
                                 daily = "relative_humidity_2m_min", timezone = TZ_CV,
                                 models = CLIM_MODELO),
                timeout_s = 120)
  n <- length(obj$daily$time)
  d <- data.frame(data = as.Date(obj$daily$time), ur_min = nv(obj$daily$relative_humidity_2m_min, n))
  z <- list(p10_ur = pct_sazonal(d$data, d$ur_min, 0.10),
            periodo = "1991–2020", modelo = CLIM_MODELO, janela_dias = CLIM_JANELA, criado_em = Sys.time())
  saveRDS(z, f)
  z
}

## Vies do modelo de previsao em relacao a MESMA reanalise da climatologia, no mesmo ponto:
## media de (previsao - reanalise) nos dias passados que existem nas duas fontes.
## Corrige o P90/P95, que vem da reanalise (grade grossa, puxada pelo mar nas ilhas).
## modelo = "era5" quando a climatologia e ERA5; NULL (padrao do Open-Meteo) se o cache for antigo.
## Recalculado a cada 7 dias e guardado em cache.
obter_vies <- function(uid, lat, lon, di, modelo = CLIM_MODELO) {
  f <- file.path(CLIM_DIR, paste0("vies_", uid, ".rds"))
  rotulo <- modelo %||% "padrao"
  z_ant <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  if (!identical(z_ant$modelo, rotulo)) z_ant <- NULL
  if (!is.null(z_ant) && as.numeric(Sys.Date() - z_ant$em) < 7) return(z_ant)
  ## Se a API falhar (ex.: HTTP 429), usa o ultimo vies guardado do mesmo produto, se houver
  tryCatch(baixar_vies(f, rotulo, lat, lon, di, modelo), error = function(e) {
    if (!is.null(z_ant)) { z_ant$antigo <- TRUE; return(z_ant) }
    stop(conditionMessage(e))
  })
}
baixar_vies <- function(f, rotulo, lat, lon, di, modelo) {
  ref <- di[di$data <= hoje_cv() - 7 & is.finite(di$tmax), ]
  if (nrow(ref) < 15) stop("poucos dias passados para estimar o viés")
  q <- list(latitude = sprintf("%.5f", lat), longitude = sprintf("%.5f", lon),
            start_date = format(min(ref$data)), end_date = format(max(ref$data)),
            daily = "temperature_2m_max,temperature_2m_min", timezone = TZ_CV)
  if (!is.null(modelo)) q$models <- modelo
  obj <- om_get(OM_ARCHIVE, q)
  n <- length(obj$daily$time)
  e <- data.frame(data = as.Date(obj$daily$time), tmax = nv(obj$daily$temperature_2m_max, n),
                  tmin = nv(obj$daily$temperature_2m_min, n))
  m <- merge(ref[, c("data", "tmax", "tmin")], e, by = "data", suffixes = c("_prev", "_rean"))
  z <- list(tmax = mean_ok(m$tmax_prev - m$tmax_rean), tmin = mean_ok(m$tmin_prev - m$tmin_rean),
            n = nrow(m), em = Sys.Date(), modelo = rotulo)
  dir.create(CLIM_DIR, showWarnings = FALSE)
  saveRDS(z, f)
  z
}

## Situacao do cache de climatologia: quantos concelhos ja estao em ERA5 (janela de 5 dias)
status_climatologia <- function() {
  ok <- vapply(CONCELHOS$id, function(uid) {
    f1 <- file.path(CLIM_DIR, paste0("clima_", uid, ".rds"))
    f2 <- file.path(CLIM_DIR, paste0("ur_", uid, ".rds"))
    a <- if (file.exists(f1)) tryCatch(clima_e_era5(readRDS(f1)), error = function(e) FALSE) else FALSE
    b <- if (file.exists(f2)) tryCatch(clima_e_era5(readRDS(f2)), error = function(e) FALSE) else FALSE
    a && b
  }, logical(1))
  list(n_era5 = sum(ok), n = length(ok), faltam = CONCELHOS$id[!ok])
}

## MIGRACAO (rodar UMA vez no Console, com a pasta do painel como diretorio de trabalho):
##   source("app.R"); migrar_climatologia_era5()
## Baixa ERA5 1991-2020 de cada concelho com pausa entre pedidos (limite da API),
## pula o que ja esta em ERA5 e apaga os caches de vies (recalculados contra o ERA5).
## Se der HTTP 429, espera 2 min e tenta o mesmo concelho de novo (ate 3 vezes).
migrar_climatologia_era5 <- function(pausa_s = 20) {
  dir.create(CLIM_DIR, showWarnings = FALSE)
  for (i in seq_len(nrow(CONCELHOS))) {
    u <- CONCELHOS[i, ]
    for (tipo in c("clima", "ur")) {
      f <- file.path(CLIM_DIR, paste0(tipo, "_", u$id, ".rds"))
      atual <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
      if (clima_e_era5(atual)) { message(u$id, " / ", tipo, ": já está em ERA5"); next }
      for (tent in 1:3) {
        r <- tryCatch({
          if (tipo == "clima") obter_climatologia(u$id, u$lat, u$lon, forcar = TRUE)
          else obter_clima_ur(u$id, u$lat, u$lon, forcar = TRUE)
          "ok"
        }, error = function(e) conditionMessage(e))
        message(u$id, " / ", tipo, ": ", r)
        if (identical(r, "ok")) break
        if (grepl("429", r)) { message("  limite da API: aguardando 2 min..."); Sys.sleep(120) } else Sys.sleep(pausa_s)
      }
      Sys.sleep(pausa_s)
    }
  }
  ## apaga so os caches de vies que nao foram calculados contra o ERA5
  for (fv in list.files(CLIM_DIR, pattern = "^vies_.*\\.rds$", full.names = TRUE)) {
    zv <- tryCatch(readRDS(fv), error = function(e) NULL)
    if (!identical(zv$modelo, CLIM_MODELO)) file.remove(fv)
  }
  st <- status_climatologia()
  message("Concluído: ", st$n_era5, " de ", st$n, " concelhos em ERA5.",
          if (length(st$faltam)) paste0(" Faltam: ", paste(st$faltam, collapse = ", "), " (rode de novo).") else "")
  invisible(st)
}

## =============================================================================
## Classificadores. Cada um devolve nivel (rotina/alerta/contingencia/calamidade), texto, resumo.
## =============================================================================
## UTCI: nivel equivalente (so usado se UTCI_DEFINE_NIVEL = TRUE) e categoria de estresse
nivel_utci <- function(u) {
  if (length(u) != 1 || !is.finite(u)) return(NA_character_)
  if (u > 46) "calamidade" else if (u > 38) "contingencia" else if (u > 32) "alerta" else "rotina"
}
categoria_utci <- function(u) {
  if (length(u) != 1 || !is.finite(u)) return("sem dado")
  if (u > 46) "estresse térmico extremo" else if (u > 38) "estresse térmico muito forte" else
    if (u > 32) "estresse térmico forte" else if (u > 26) "estresse térmico moderado" else "ausência de estresse térmico ou estresse leve"
}
## Indice de calor (Heat Index) do NWS: regressao de Rothfusz (1990) sobre Steadman (1979).
## Entrada em °C e UR (%); saida em °C. So informativo (sem validacao para Cabo Verde).
calcular_heat_index <- function(t_c, ur) {
  t  <- t_c * 9 / 5 + 32                                        # a formula usa °F
  hi <- 0.5 * (t + 61 + (t - 68) * 1.2 + ur * 0.094)            # formula simples (Steadman)
  usa <- which(is.finite(hi) & is.finite(t) & (hi + t) / 2 >= 80) # regressao so se a media >= 80 °F
  if (length(usa)) {
    tt <- t[usa]; rh <- ur[usa]
    r <- -42.379 + 2.04901523 * tt + 10.14333127 * rh - 0.22475541 * tt * rh -
      0.00683783 * tt^2 - 0.05481717 * rh^2 + 0.00122874 * tt^2 * rh +
      0.00085282 * tt * rh^2 - 0.00000199 * tt^2 * rh^2
    a1 <- rh < 13 & tt >= 80 & tt <= 112                        # ajuste para ar muito seco
    r[a1] <- r[a1] - ((13 - rh[a1]) / 4) * sqrt((17 - abs(tt[a1] - 95)) / 17)
    a2 <- rh > 85 & tt >= 80 & tt <= 87                         # ajuste para ar muito umido
    r[a2] <- r[a2] + ((rh[a2] - 85) / 10) * ((87 - tt[a2]) / 5)
    hi[usa] <- r
  }
  (hi - 32) * 5 / 9                                             # volta para °C
}
## Categorias do NWS convertidas para °C (80, 90, 103 e 125 °F).
categoria_heat_index <- function(h) {
  if (length(h) != 1 || !is.finite(h)) return(NA_character_)
  if (h >= 51.7) "perigo extremo" else if (h >= 39.4) "perigo"
  else if (h >= 32.2) "cautela extrema" else if (h >= 26.7) "cautela" else "abaixo da primeira categoria"
}
## Tempestade: nivel pela chuva acumulada no dia, com os limiares de dias de chuva intensa
## do ETCCDI/CLIMDEX (R20mm: >= 20 mm) e do CCKP/Banco Mundial (r50mm: >= 50 mm).
## Ligar 20 mm ao nivel 1 e 50 mm ao nivel 2 e escolha do painel (provisoria, a validar com o INMG).
## Nivel 3 so por decisao manual. Chuva por hora (h) e vento (w) nao definem o nivel.
nivel_tempestade_dia <- function(h, d, w) {
  if (!is.finite(d)) return(NA_character_)
  if (d >= 50) "contingencia" else if (d >= 20) "alerta" else "rotina"
}
## Qualidade do ar (media de 24 h, µg/m³). Diretrizes de qualidade do ar da OMS (2021), valores de 24 h:
## AQG MP10 45 / MP2,5 15 -> nivel 1; meta intermediaria 2 (100 / 50) -> nivel 2;
## meta intermediaria 1 (150 / 75) -> nivel 3. A correspondencia com os niveis e provisoria.
nivel_mp <- function(pm10, pm25) {
  n10 <- if (!is.finite(pm10)) NA else if (pm10 > 150) "calamidade" else if (pm10 > 100) "contingencia" else
    if (pm10 > 45) "alerta" else "rotina"
  n25 <- if (!is.finite(pm25)) NA else if (pm25 > 75) "calamidade" else if (pm25 > 50) "contingencia" else
    if (pm25 > 15) "alerta" else "rotina"
  pior_nivel(c(n10, n25))
}
vento_criterio <- function(di) if (TEMPESTADE_USAR_RAJADA) di$rajada_max else di$vento_max
sem <- function(txt) list(nivel = NA_character_, texto = txt, resumo = "sem dado")

## Normal de Tmax do mes de cada data, sempre como vetor numerico simples
## (o cache antigo guardava como array, o que quebrava o rle()).
normal_do_mes <- function(clima, datas) {
  if (is.null(clima) || is.null(clima$normal_tmax)) return(rep(NA_real_, length(datas)))
  nm <- names(clima$normal_tmax); v <- as.numeric(clima$normal_tmax)
  as.numeric(v[match(as.character(as.integer(format(datas, "%m"))), nm)])
}

## Onda de calor por percentis locais, P90/P95 sazonais do concelho (ERA5 1991-2020). Limiares provisorios:
##   1 Alerta:       Tmax > P90 por 2+ dias seguidos, ou onda (Tmax e Tmin > P90 por 3+ dias) em curso ou prevista
##   2 Contingencia: Tmax > P95 e Tmin > P90 por 3+ dias seguidos
##   3 Calamidade:   a condicao do nivel 2 por 5+ dias seguidos
ONDA_DIAS <- c(quente = 2, onda = 3, contingencia = 3, calamidade = 5)

## P90 do dia do ano, ja somado ao vies do modelo de previsao (ver obter_vies)
p90_do_dia <- function(clima, datas, var = "p90_tmax") {
  v <- clima[[var]]
  if (is.null(v)) return(rep(NA_real_, length(datas)))
  vies <- clima$vies[[if (var == "p90_tmin") "tmin" else "tmax"]] %||% 0
  if (!is.finite(vies)) vies <- 0
  as.numeric(v[pmin(as.integer(format(datas, "%j")), 365)]) + vies
}

## P10 local da UR minima para cada data (ERA5 1991-2020); NA se o cache ainda nao existe.
## So referencia: nao define nivel.
p10_ur_do_dia <- function(clima, datas) {
  v <- clima$p10_ur
  if (is.null(v)) return(rep(NA_real_, length(datas)))
  as.numeric(v[pmin(as.integer(format(datas, "%j")), 365)])
}

classificar_onda_tmax <- function(di, clima, hoje) {
  if (is.null(di) || is.null(clima) || is.null(clima$p90_tmax)) return(sem("Sem previsão ou climatologia P90."))
  ## Sem o viés previsão × ERA5 o P90 fica baixo demais (o ERA5 subestima a Tmáx na costa) e o painel
  ## daria alerta falso de calor. Nesse caso o calor fica "sem leitura" até a próxima atualização.
  if (is.null(clima$vies) || !is.finite(clima$vies$tmax %||% NA))
    return(sem("Viés previsão × ERA5 indisponível (limite diário da API Open-Meteo atingido). O nível de calor volta na próxima atualização."))
  di <- di[order(di$data), ]
  di$p90  <- p90_do_dia(clima, di$data, "p90_tmax")
  di$p95  <- p90_do_dia(clima, di$data, "p95_tmax")
  di$p90n <- p90_do_dia(clima, di$data, "p90_tmin")
  quente <- as.vector(is.finite(di$tmax) & is.finite(di$p90)  & di$tmax > di$p90)
  noite  <- as.vector(is.finite(di$tmin) & is.finite(di$p90n) & di$tmin > di$p90n)
  muito  <- as.vector(is.finite(di$tmax) & is.finite(di$p95)  & di$tmax > di$p95)
  cond_a <- quente & noite
  cond_e <- muito & noite
  ih <- which(di$data == hoje); if (!length(ih)) return(sem("Previsão sem o dia de hoje."))
  ## dias seguidos ate hoje em que a condicao vale
  seguidos <- function(x) { n <- 0; i <- ih; while (i >= 1 && x[i]) { n <- n + 1; i <- i - 1 }; n }
  ## maior sequencia prevista (dias futuros, ou continuando a de hoje)
  prevista <- function(x) {
    f <- x[di$data > hoje]; r <- rle(f)
    m <- if (length(f) && any(r$values)) max(r$lengths[r$values]) else 0
    k <- 0; if (x[ih]) while (k < length(f) && f[k + 1]) k <- k + 1
    max(m, if (x[ih]) seguidos(x) + k else 0)
  }
  nQ <- seguidos(quente); nA <- seguidos(cond_a); nE <- seguidos(cond_e)
  pA <- prevista(cond_a)
  nivel <- if (nE >= ONDA_DIAS[["calamidade"]]) "calamidade" else
    if (nE >= ONDA_DIAS[["contingencia"]]) "contingencia" else
      if (nA >= ONDA_DIAS[["onda"]] || nQ >= ONDA_DIAS[["quente"]] || pA >= ONDA_DIAS[["onda"]]) "alerta" else "rotina"
  aviso_clima <- paste0(if (!clima_e_era5(clima)) " ATENÇÃO: climatologia antiga (não ERA5); rode migrar_climatologia_era5()." else "",
                        if (isTRUE(clima$vies$antigo)) paste0(" Viés de ", format(clima$vies$em, "%d/%m"), " (último disponível).") else "")
  list(nivel = nivel,
       texto = paste0("Tmáx hoje ", fmt_val(di$tmax[ih], 1, " °C"), " (P90 local ", fmt_val(di$p90[ih], 1, " °C"),
                      "; P95 ", fmt_val(di$p95[ih], 1, " °C"), "); Tmín hoje ", fmt_val(di$tmin[ih], 1, " °C"),
                      " (P90 ", fmt_val(di$p90n[ih], 1, " °C"), "). Dias seguidos: Tmáx > P90: ", nQ,
                      "; Tmáx e Tmín > P90: ", nA, "; Tmáx > P95 e Tmín > P90: ", nE,
                      ". Maior sequência prevista com Tmáx e Tmín > P90: ", pA, ".", aviso_clima),
       resumo = paste0("Tmáx ", fmt_val(di$tmax[ih], 0, "°"), " (P90 ", fmt_val(di$p90[ih], 0, "°"), ")"))
}

classificar_ehf <- function(di, clima, hoje) {
  if (is.null(di) || is.null(clima) || !is.finite(clima$ehf85 %||% NA)) return(sem("Sem série ou climatologia para o EHF."))
  di <- di[order(di$data), ]
  ehf <- calcular_ehf_serie((di$tmax + di$tmin) / 2, clima$t95)
  ih <- which(di$data == hoje); if (!length(ih) || !is.finite(ehf[ih])) return(sem("EHF não calculável hoje."))
  pos <- is.finite(ehf) & ehf > 1e-6
  n <- 0; i <- ih; while (i >= 1 && pos[i]) { n <- n + 1; i <- i - 1 }
  e <- ehf[ih]; e85 <- clima$ehf85
  nivel <- if (n >= 3) { if (e >= 3 * e85) "calamidade" else if (e > e85) "contingencia" else "alerta" }
           else if (pos[ih] || any(pos[di$data > hoje])) "alerta" else "rotina"
  sev <- if (n >= 3) { if (e >= 3 * e85) "onda extrema" else if (e > e85) "onda severa" else "onda de baixa intensidade" }
         else if (pos[ih]) "EHF positivo, sem onda confirmada" else "sem excesso de calor"
  list(nivel = if (EHF_DEFINE_NIVEL) nivel else NA_character_,
       info  = !EHF_DEFINE_NIVEL,
       texto = paste0("EHF hoje ", fmt_val(e, 2, " °C²"), " (EHF85 ", fmt_val(e85, 2), "; 3×EHF85 ",
                      fmt_val(3 * e85, 2), "); dias seguidos com EHF positivo: ", n,
                      if (any(pos[di$data > hoje])) "; EHF positivo previsto nos próximos dias" else "",
                      if (!EHF_DEFINE_NIVEL) paste0(". Classificação de Nairn e Fawcett: ", sev,
                                                    " (só informativo; não define o nível).") else "."),
       resumo = paste0("EHF ", fmt_val(e, 1)))
}

classificar_utci <- function(di, hoje) {
  if (is.null(di)) return(sem("Sem previsão local."))
  ih <- which(di$data == hoje); if (!length(ih)) return(sem("Previsão sem o dia de hoje."))
  u <- if (!is.null(di$utci_sust)) di$utci_sust[ih] else di$utci_max[ih]
  list(nivel = if (UTCI_DEFINE_NIVEL) nivel_utci(u) else NA_character_,
       info  = !UTCI_DEFINE_NIVEL,
       texto = paste0("UTCI (com sol) mantido por pelo menos ", UTCI_HORAS_MIN, " h hoje: ",
                      fmt_val(u, 1, " °C"), "; pico de 1 h: ", fmt_val(di$utci_max[ih], 1, " °C"),
                      if (!UTCI_DEFINE_NIVEL && is.finite(u))
                        paste0(". Pela escala internacional: ", categoria_utci(u),
                               " (só informativo; não define o nível).") else "."),
       resumo = paste0("UTCI ", fmt_val(u, 0, "°"), " (", UTCI_HORAS_MIN, " h)"))
}

classificar_heat_index <- function(di, hoje) {
  if (is.null(di) || is.null(di$hi_max)) return(sem("Sem previsão local."))
  ih <- which(di$data == hoje); if (!length(ih)) return(sem("Previsão sem o dia de hoje."))
  h <- di$hi_max[ih]
  cat <- categoria_heat_index(h)
  list(nivel = NA_character_,   ## nunca define o nivel: so informativo
       info  = TRUE,
       texto = paste0("Índice de calor (NWS) máximo hoje: ", fmt_val(h, 1, " °C"),
                      if (!is.na(cat)) paste0(". Categoria do NWS: ", cat,
                                              " (só informativo; não define o nível; sem validação para Cabo Verde).") else "."),
       resumo = paste0("IC ", fmt_val(h, 0, "°")))
}

## Baixa umidade: nao ha limiar validado para Cabo Verde, entao o evento NAO define nivel.
## Mostra a UR minima prevista comparada ao P10 local da epoca (ERA5 1991-2020).
classificar_umidade <- function(di, clima, hoje) {
  if (is.null(di)) return(sem("Sem previsão local."))
  ih <- which(di$data == hoje); if (!length(ih)) return(sem("Previsão sem o dia de hoje."))
  ur <- di$ur_min[ih]
  if (is.null(clima$p10_ur))
    return(list(nivel = NA_character_, info = TRUE,
                texto = paste0("UR mínima hoje: ", fmt_val(ur, 0, "%"), "; P10 local ainda não calculado."),
                resumo = paste0("UR mín ", fmt_val(ur, 0, "%"))))
  p10_dia <- function(d) as.numeric(clima$p10_ur[pmin(as.integer(format(d, "%j")), 365)])
  p10 <- p10_dia(hoje)
  fut <- di[di$data > hoje & di$data <= hoje + 3, ]
  n_fut <- sum(fut$ur_min < p10_dia(fut$data), na.rm = TRUE)   ## dias previstos abaixo do P10
  seco <- is.finite(ur) && is.finite(p10) && ur < p10
  list(nivel = NA_character_, info = TRUE,
       texto = paste0("UR mínima hoje ", fmt_val(ur, 0, "%"), " (P10 local para a época: ", fmt_val(p10, 0, "%"), "): ",
                      if (seco) "muito seco para a época" else "dentro do habitual para a época",
                      "; dias abaixo do P10 nos próximos 3 dias: ", n_fut,
                      ". Só informativo: não há limiar de baixa umidade validado para Cabo Verde."),
       resumo = paste0("UR mín ", fmt_val(ur, 0, "%"), " · P10 ", fmt_val(p10, 0, "%")))
}

classificar_tempestade <- function(di, hoje) {
  if (is.null(di)) return(sem("Sem previsão local."))
  w <- vento_criterio(di); ih <- which(di$data == hoje)
  if (!length(ih)) return(sem("Previsão sem o dia de hoje."))
  nivel <- nivel_tempestade_dia(di$chuva_max_h[ih], di$chuva_dia[ih], w[ih])
  fut <- which(di$data > hoje & di$data <= hoje + 3)
  nf <- vapply(fut, function(k) nivel_tempestade_dia(di$chuva_max_h[k], di$chuva_dia[k], w[k]), character(1))
  if (identical(nivel, "rotina") && any(nf %in% NIVEIS_ATIVOS)) nivel <- "alerta"
  list(nivel = nivel,
       texto = paste0("Chuva hoje: ", fmt_val(di$chuva_dia[ih], 1, " mm/dia"),
                      " (≥ 20 mm nível 1; ≥ 50 mm nível 2). Pior nível previsto nos próximos 3 dias: ",
                      nivel_label(pior_nivel(nf)), ". Só informativo (sem critério validado para Cabo Verde): máx. ",
                      fmt_val(di$chuva_max_h[ih], 1, " mm/h"), " e ",
                      if (TEMPESTADE_USAR_RAJADA) "rajada " else "vento ", fmt_val(w[ih], 0, " km/h"), "."),
       resumo = paste0(fmt_val(di$chuva_dia[ih], 0, " mm"), " · ", fmt_val(w[ih], 0, " km/h")))
}

classificar_ar <- function(cams, hoje) {
  cams_txt <- if (!is.null(cams) && isTRUE(cams$media24$n >= 12)) paste0(
    "CAMS (média 24 h): MP10 ", fmt_val(cams$media24$pm10, 0, " µg/m³"), ", MP2,5 ",
    fmt_val(cams$media24$pm25, 0, " µg/m³"), ".") else "CAMS indisponível."
  if (!is.null(cams) && isTRUE(cams$media24$n >= 12)) {
    return(list(nivel = nivel_mp(cams$media24$pm10, cams$media24$pm25),
                texto = cams_txt,
                resumo = paste0("MP2,5 ", fmt_val(cams$media24$pm25, 0, " µg/m³"), " (CAMS)"), fonte = "CAMS"))
  }
  sem("CAMS sem leitura.")
}

## Sargaco: so informativo. Usa o registro de encalhes da Sala (ultimos 7 dias no concelho).
classificar_sargaco <- function(reg, uid, hoje) {
  r <- if (!is.null(reg) && nrow(reg)) reg[reg$concelho_id == uid, , drop = FALSE] else NULL
  if (!is.null(r) && nrow(r)) {
    r$dobs <- data_iso(r$data_observacao)
    r <- r[is.finite(r$dobs) & r$dobs >= hoje - 7 & r$dobs <= hoje, , drop = FALSE]
  }
  if (is.null(r) || !nrow(r))
    return(list(nivel = NA_character_, info = TRUE,
                texto = "Nenhum encalhe registrado pela Sala neste concelho nos últimos 7 dias. Ver detecção por satélite na aba Sargaço.",
                resumo = "Sem registro (7 dias)"))
  r <- r[order(r$dobs, decreasing = TRUE), ]
  odor <- any(r$odor %in% "Sim")
  list(nivel = NA_character_, info = TRUE,
       texto = paste0(nrow(r), if (nrow(r) == 1) " encalhe registrado" else " encalhes registrados",
                      " nos últimos 7 dias; mais recente em ", format(r$dobs[1], "%d/%m"),
                      if (nzchar(r$local[1] %||% "")) paste0(" (", r$local[1], ")") else "",
                      ", fonte: ", r$fonte[1], ".",
                      if (odor) " Odor de ovo podre (gás sulfídrico) relatado." else ""),
       resumo = paste0("Encalhe ", format(r$dobs[1], "%d/%m"), if (odor) " · odor" else ""))
}

## Junta varias fontes de um evento: nivel = pior; texto = lista.
combinar <- function(fontes, resumo) {
  niv <- vapply(fontes, function(f) as.character(f$nivel %||% NA_character_), character(1))
  list(nivel = pior_nivel(niv),
       detalhe = paste(vapply(fontes, function(f) paste0(f$nome, " → ", if (isTRUE(f$info)) "Informativo" else nivel_label(f$nivel), ". ", f$texto),
                              character(1)), collapse = " || "),
       resumo = resumo)
}

## =============================================================================
## Risco
## =============================================================================
## So os eventos que definem nivel (AXIS_RISCO) entram no risco; os informativos ficam de fora
calcular_risco <- function(niveis) {
  ids <- AXIS_RISCO
  P <- vapply(ids, function(a) {
    l <- niveis[[a]] %||% NA_character_
    if (!is.na(l) && l %in% names(SEVERITY_RANK)) unname(SEVERITY_RANK[[l]]) else NA_real_
  }, numeric(1))
  I <- unname(IMPACTO_REF[ids])
  NR <- P * I
  data.frame(eixo = ids, evento = vapply(ids, function(a) AXES[[a]]$evento, character(1)),
             nivel = vapply(ids, function(a) niveis[[a]] %||% NA_character_, character(1)),
             P = unname(P), I = unname(I), NR = unname(NR), categoria = categoria_risco(NR),
             stringsAsFactors = FALSE, row.names = NULL)
}
resumo_npr <- function(rdf) {
  v <- rdf[!is.na(rdf$NR), , drop = FALSE]
  base <- list(n_validos = nrow(v), n_total = nrow(rdf))
  if (!nrow(v)) return(c(base, list(npr = NA_real_, categoria = NA_character_, dominantes = character(0))))
  m <- max(v$NR)
  c(base, list(npr = m, categoria = categoria_risco(m), dominantes = v$evento[v$NR == m]))
}

## =============================================================================
## DADOS OFICIAIS EMBUTIDOS (extraidos dos sites oficiais em 02/12/2026; conferidos)
## -----------------------------------------------------------------------------
## CENSO2021 — INE Cabo Verde, V Recenseamento Geral da Populacao e Habitacao (RGPH 2021):
##  * "Quadros por Concelho 2021" (xlsx por concelho): pop residente por grupos etarios e sexo (Tab. 1),
##    aptidao para ler e escrever, 6+ anos (Tab. 7), nivel de instrucao, 4+ anos (Tab. 9; usado 25+),
##    estatuto de deficiencia, 5+ anos (Tab. 45).
##  * "Parque habitacional e condicoes de vida - RGPH 2021" (pdf): edificios habitados (Tab. 21),
##    paredes sem revestimento - pedra ou bloco a vista (Tab. 9), cobertura de palha, bidao ou outro
##    material (Tab. 10), grandes reparacoes + muito degradado (Tab. 11), barraca + contentor/improvisado
##    + outro local habitado (Tab. 14), alojamentos de residencia habitual sem banho/duche, sem sanita
##    ou latrina, sem cozinha, com eletricidade e sem agua canalizada (Tab. 17).
##  Conferencia: soma da populacao dos 22 concelhos = 491 233 (total nacional do Censo 2021).
## SAUDE_CONCELHO_2022 — Ministerio da Saude, Relatorio Estatistico 2022: obitos e taxa bruta de
##  mortalidade por concelho de residencia (Tab. 27), obitos por grupo de causas (Tab. 42) e
##  efetivos de saude por concelho (Tab. 154; RG de Santiago e Santa Catarina do Fogo sem efetivos
##  proprios listados e sem Delegacia de Saude em 2022, Tab. 175).
## NOTIF_DELEGACIA_2022 — mesmo relatorio, casos notificados de doencas prioritarias por Delegacia
##  de Saude (Tab. 46; diarreias = sem + com desidratacao). Somas conferem com os totais nacionais (Tab. 44).
## =============================================================================
CENSO2021 <- tribble(
  ~id, ~pop, ~mulheres, ~a014, ~a1564, ~a65, ~a04, ~lit_tot, ~lit_nao, ~def_tot, ~def_com, ~ed25_tot, ~ed25_sec, ~edificios, ~pct_sem_revest, ~pct_cobertura_precaria, ~pct_mau_estado, ~pct_improvisado, ~pct_sem_banho, ~pct_sem_sanita, ~pct_sem_cozinha, ~pct_eletricidade, ~pct_sem_agua_canal,
  "ribeira_grande", 15128, 7062, 3574, 9892, 1662, 1025, 13886, 2200, 14103, 2344, 9502, 3292, 5883, 34.6, 6.8, 18.3, 0.3, 49.5, 17.1, 12.9, 92.4, 11.1,
  "paul", 5770, 2592, 1286, 3941, 543, 352, 5329, 948, 5418, 648, 3696, 1128, 2010, 29.4, 16.3, 18.4, 1.2, 49.4, 24.8, 16.2, 91.9, 16.8,
  "porto_novo", 16052, 7633, 4150, 10584, 1318, 1149, 14620, 2343, 14903, 1739, 9478, 2945, 5971, 39.9, 6.9, 21.0, 0.3, 50.1, 24.1, 16.5, 91.0, 17.9,
  "sao_vicente", 75845, 37373, 17719, 51856, 6270, 5737, 68984, 6059, 70108, 8504, 45789, 22744, 22942, 18.6, 0.9, 7.5, 5.7, 36.4, 11.6, 10.7, 92.3, 29.4,
  "ribeira_brava", 6996, 3344, 1627, 4494, 875, 466, 6422, 702, 6530, 865, 4295, 1109, 2815, 16.2, 1.2, 15.9, 0.0, 44.5, 20.2, 8.6, 91.1, 11.8,
  "tarrafal_sn", 5310, 2585, 1363, 3435, 512, 425, 4785, 614, 4885, 592, 3105, 944, 1982, 21.0, 0.2, 9.4, 0.1, 41.6, 10.1, 9.1, 94.3, 4.4,
  "sal", 33615, 15669, 9701, 22856, 1058, 3404, 29571, 1762, 30211, 2425, 19007, 10672, 6786, 11.9, 0.9, 8.0, 3.6, 29.7, 11.3, 12.1, 91.8, 26.6,
  "boa_vista", 12798, 5927, 3849, 8385, 564, 1420, 11142, 710, 11378, 839, 7341, 3737, 3193, 11.8, 10.6, 7.9, 2.0, 40.6, 16.0, 16.7, 90.6, 43.9,
  "maio", 6330, 3150, 1714, 4058, 558, 542, 5685, 617, 5788, 795, 3782, 1477, 2480, 5.7, 0.1, 6.5, 0.1, 48.0, 7.6, 13.9, 93.8, 18.1,
  "praia", 145378, 73575, 42113, 96953, 6312, 14153, 128262, 8679, 131225, 11817, 78506, 46099, 32922, 25.1, 1.0, 11.7, 1.0, 44.2, 13.4, 15.7, 92.1, 31.7,
  "rg_santiago", 7757, 3928, 2286, 4917, 554, 772, 6827, 1121, 6985, 647, 4057, 1163, 2257, 20.4, 0.5, 9.2, 1.6, 74.5, 43.0, 28.9, 93.2, 34.4,
  "sao_domingos", 14051, 7136, 4312, 8675, 1064, 1324, 12414, 1317, 12727, 1414, 7312, 2787, 4040, 21.4, 1.5, 12.7, 0.7, 76.0, 33.5, 26.4, 89.9, 55.5,
  "sl_orgaos", 6328, 3191, 1815, 3907, 606, 601, 5592, 706, 5727, 585, 3422, 1248, 1838, 17.0, 0.3, 9.6, 0.1, 66.7, 26.1, 9.7, 90.0, 32.1,
  "santa_cruz", 25152, 12702, 8378, 15277, 1497, 2731, 21846, 2877, 22421, 2441, 12240, 4472, 7182, 21.9, 0.8, 11.4, 0.3, 70.4, 36.6, 36.5, 80.2, 34.5,
  "ss_mundo", 7482, 3809, 2181, 4561, 740, 693, 6646, 1084, 6789, 614, 3942, 1314, 2325, 22.4, 0.1, 5.3, 0.1, 76.4, 36.8, 42.4, 91.2, 68.6,
  "santa_catarina", 37982, 20039, 11893, 23218, 2871, 3884, 33258, 4517, 34098, 3879, 19249, 7498, 11933, 16.3, 1.2, 8.5, 0.0, 65.8, 26.4, 18.4, 83.8, 40.1,
  "sao_miguel", 12966, 6841, 3918, 7834, 1214, 1310, 11394, 1760, 11656, 1544, 6732, 2217, 5014, 23.1, 0.5, 13.6, 0.4, 75.5, 34.2, 12.6, 87.6, 42.9,
  "tarrafal", 16892, 8849, 5063, 10535, 1294, 1650, 14888, 2266, 15242, 2048, 8912, 3345, 6326, 13.8, 0.6, 4.7, 0.1, 54.3, 23.8, 14.6, 83.8, 17.6,
  "sao_filipe", 20927, 10421, 6067, 13013, 1847, 2004, 18478, 2220, 18923, 1442, 11406, 3508, 7226, 17.7, 1.1, 5.7, 0.3, 49.6, 14.9, 7.4, 85.4, 17.8,
  "sc_fogo", 4743, 2320, 1539, 2851, 353, 556, 4093, 561, 4187, 305, 2380, 608, 1664, 29.7, 0.5, 5.8, 0.4, 43.2, 20.0, 4.4, 81.7, 21.3,
  "mosteiros", 8084, 4011, 2518, 4907, 659, 796, 7140, 1045, 7288, 789, 4303, 1237, 3313, 27.9, 0.2, 1.6, 0.1, 53.7, 9.2, 5.7, 89.5, 16.6,
  "brava", 5647, 2713, 1673, 3566, 408, 546, 4985, 568, 5101, 745, 3184, 989, 2199, 19.7, 0.2, 16.2, 0.2, 53.2, 14.6, 8.5, 95.9, 12.5
)

SAUDE_CONCELHO_2022 <- tribble(
  ~id, ~obitos, ~taxa_mort_1000, ~obitos_circ, ~obitos_resp, ~obitos_infec, ~efetivos_saude,
  "ribeira_grande", 168, 11, 45, 35, 13, 162,
  "paul", 60, 10.3, 22, 11, 2, 40,
  "porto_novo", 106, 6.5, 15, 28, 9, 80,
  "sao_vicente", 578, 7.4, 148, 99, 39, 768,
  "ribeira_brava", 73, 10.2, 27, 6, 2, 41,
  "tarrafal_sn", 44, 8, 14, 2, 1, 38,
  "sal", 103, 2.9, 31, 17, 8, 182,
  "boa_vista", 50, 3.7, 17, 4, 5, 67,
  "maio", 37, 5.7, 9, 2, 3, 45,
  "praia", 673, 4.5, 231, 40, 83, 1464,
  "rg_santiago", 38, 4.8, 5, 3, 2, 0,
  "sao_domingos", 74, 5.1, 26, 6, 4, 55,
  "sl_orgaos", 35, 5.4, 9, 2, 1, 35,
  "santa_cruz", 146, 5.7, 63, 11, 21, 73,
  "ss_mundo", 57, 7.5, 16, 2, 4, 32,
  "santa_catarina", 283, 7.3, 87, 33, 42, 237,
  "sao_miguel", 81, 6.2, 27, 12, 8, 50,
  "tarrafal", 157, 9.1, 34, 12, 25, 56,
  "sao_filipe", 115, 5.4, 56, 13, 8, 155,
  "sc_fogo", 28, 5.8, 8, 2, 1, 0,
  "mosteiros", 54, 6.6, 17, 3, 4, 49,
  "brava", 38, 6.6, 19, 1, 4, 41
)

NOTIF_DELEGACIA_2022 <- tribble(
  ~delegacia, ~diarreia_m5, ~diarreia_5mais, ~diarreia_sangue, ~ira_m5, ~ira_5mais, ~pneumonia_m5, ~pneumonia_5mais, ~gripal_m5, ~gripal_5mais, ~meningite, ~paludismo_importado,
  "RG", 417, 372, 46, 371, 296, 21, 149, 1010, 921, 0, 0,
  "PN", 356, 679, 70, 897, 2067, 25, 121, 393, 1505, 0, 0,
  "PL", 43, 138, 27, 159, 290, 3, 13, 68, 473, 0, 0,
  "SV", 3512, 3605, 85, 11631, 6697, 285, 530, 648, 2263, 5, 1,
  "RB", 118, 186, 5, 60, 48, 2, 3, 214, 341, 0, 0,
  "TSN", 147, 212, 12, 0, 1, 2, 8, 298, 321, 0, 0,
  "SL", 1089, 1373, 57, 1736, 986, 64, 67, 1413, 2396, 0, 0,
  "BV", 588, 758, 94, 863, 806, 13, 8, 667, 828, 0, 1,
  "MA", 113, 159, 4, 301, 471, 9, 24, 169, 226, 0, 0,
  "PR", 3788, 1792, 101, 12189, 4832, 242, 152, 1264, 1408, 12, 22,
  "SD", 121, 237, 7, 64, 35, 1, 5, 226, 397, 0, 0,
  "SC", 988, 836, 31, 1808, 765, 224, 230, 323, 486, 8, 1,
  "SZ", 504, 592, 38, 1176, 1055, 9, 20, 364, 367, 0, 0,
  "SLO", 103, 168, 3, 194, 232, 8, 3, 301, 400, 0, 0,
  "TL", 419, 252, 0, 753, 543, 17, 11, 1011, 755, 1, 1,
  "SM", 208, 191, 24, 1069, 1337, 37, 50, 128, 67, 0, 0,
  "SF", 447, 571, 28, 1052, 1280, 26, 65, 797, 877, 0, 1,
  "MO", 49, 84, 0, 48, 22, 5, 25, 729, 838, 0, 0,
  "BR", 116, 154, 11, 238, 511, 7, 15, 151, 257, 0, 0
)

## Delegacia de Saude que notifica por cada concelho. Em 2022 havia 19 delegacias (Tab. 175):
## Ribeira Grande de Santiago, Sao Salvador do Mundo e Santa Catarina do Fogo nao tinham delegacia
## propria. A associacao abaixo desses tres concelhos a delegacia vizinha e INFERIDA pelo painel
## (Praia, Santa Catarina e Sao Filipe) e precisa ser confirmada com o INSP/Ministerio da Saude.
DELEGACIA_DE <- c(ribeira_grande = "RG", paul = "PL", porto_novo = "PN", sao_vicente = "SV", ribeira_brava = "RB",
                  tarrafal_sn = "TSN", sal = "SL", boa_vista = "BV", maio = "MA", praia = "PR", rg_santiago = "PR",
                  sao_domingos = "SD", sl_orgaos = "SLO", santa_cruz = "SZ", ss_mundo = "SC", santa_catarina = "SC",
                  sao_miguel = "SM", tarrafal = "TL", sao_filipe = "SF", sc_fogo = "SF", mosteiros = "MO", brava = "BR")
DELEGACIA_INFERIDA <- c("rg_santiago", "ss_mundo", "sc_fogo")

## Indicadores de saude por concelho (base para a aba Clima e Saude).
## Taxas de notificacao por 10 mil habitantes calculadas pelo painel com a populacao do Censo 2021
## da area da delegacia (menores de 5 anos: populacao 0-4). O Ministerio usa outra populacao de
## referencia (projecao), entao os valores nao coincidem exatamente com a Tab. 45 do relatorio.
indicadores_saude <- function() {
  c21 <- as.data.frame(CENSO2021)
  c21$delegacia <- unname(DELEGACIA_DE[c21$id])
  area <- aggregate(cbind(pop, a04) ~ delegacia, data = c21, FUN = sum)
  nt <- merge(as.data.frame(NOTIF_DELEGACIA_2022), area, by = "delegacia")
  nt$tx_diarreia_m5 <- round(nt$diarreia_m5 / nt$a04 * 1e4, 1)
  nt$tx_ira_m5      <- round(nt$ira_m5 / nt$a04 * 1e4, 1)
  nt$tx_pneumonia   <- round((nt$pneumonia_m5 + nt$pneumonia_5mais) / nt$pop * 1e4, 1)
  nt$tx_diarreia    <- round((nt$diarreia_m5 + nt$diarreia_5mais) / nt$pop * 1e4, 1)
  x <- merge(c21, as.data.frame(SAUDE_CONCELHO_2022), by = "id")
  x <- merge(x, nt[, c("delegacia", "tx_diarreia_m5", "tx_ira_m5", "tx_pneumonia", "tx_diarreia")], by = "delegacia", all.x = TRUE)
  x$pct_65 <- round(x$a65 / x$pop * 100, 1)
  x$pct_m5 <- round(x$a04 / x$pop * 100, 1)
  x$efetivos_10mil <- round(x$efetivos_saude / x$pop * 1e4, 1)
  x$mort_circ_10mil <- round(x$obitos_circ / x$pop * 1e4, 1)
  x$mort_resp_10mil <- round(x$obitos_resp / x$pop * 1e4, 1)
  x$delegacia_inferida <- x$id %in% DELEGACIA_INFERIDA
  x[match(CONCELHOS$id, x$id), ]
}

## =============================================================================
## SARGACO — Copernicus Marine Service (produto MULTIOBS_GLO_BGC_SURFACE_NRT_015_016,
## "Floating Sargassum algae detection Index from satellite observations", CLS;
## DOI 10.48670/mds-00363). Cobre 5°S–40°N e 100°W–13°E, incluindo Cabo Verde.
## Camada usada: media semanal multissensor (OLCI + MODIS), grade de 0,01° (~1 km).
## Acesso aberto pelo WMTS (sem chave): mapa em tiles e consulta do valor num ponto.
## O identificador do conjunto muda quando a Copernicus publica nova versao (sufixo _AAAAMM):
## se o mapa parar de aparecer, conferir o novo ID no catalogo e trocar SARG_DATASET.
## =============================================================================
SARG_PRODUTO  <- "MULTIOBS_GLO_BGC_SURFACE_NRT_015_016"
SARG_DATASET  <- "cmems_obs-mob_glo_bgc_nrt_mr_multi_P7D-m_202611"
SARG_WMTS     <- "https://wmts.marine.copernicus.eu/teroWmts"
SARG_ESTILO   <- c(nfai = "cmap:viridis", flag_nfai = "cmap:rainbow")
SARG_REG_FILE <- "registro_sargaco.csv"
SARG_FONTES_REG <- c("Delegacia de Saúde", "Câmara Municipal", "Proteção Civil", "Ministério do Mar",
                     "Capitania / Polícia Marítima", "Imprensa", "Cidadão / outro")

## Data no formato AAAA-MM-DD; texto vazio ou invalido vira NA (sem erro)
data_iso <- function(x) as.Date(as.character(x), format = "%Y-%m-%d")

sarg_camada <- function(var) paste0(SARG_PRODUTO, "/", SARG_DATASET, "/", var)

## Datas disponiveis da composicao semanal (lidas do GetCapabilities do conjunto):
## devolve list(ultima, inicio). Cada data e a media dos 7 dias que terminam nela.
sarg_ultima_data <- function() {
  resp <- httr::GET(paste0(SARG_WMTS, "/", SARG_PRODUTO, "/", SARG_DATASET),
                    query = list(service = "WMTS", request = "GetCapabilities"),
                    httr::timeout(25), httr::user_agent("Painel-Cabo-Verde/5.0"))
  if (httr::status_code(resp) != 200) stop("Copernicus Marine: HTTP ", httr::status_code(resp))
  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  m <- regmatches(txt, regexpr("<Default>[^<]+</Default>", txt))
  if (!length(m)) stop("Copernicus Marine: data da camada não encontrada")
  v <- regmatches(txt, regexpr("<Value>[^<]+</Value>", txt))
  ini <- if (length(v)) as.Date(substr(gsub("</?Value>", "", v), 1, 10)) else NA
  list(ultima = as.Date(substr(gsub("</?Default>", "", m), 1, 10)), inicio = ini)
}

## Endereco dos tiles (padrao WMTS, EPSG:3857) para o Leaflet
sarg_tile_url <- function(var, data) {
  paste0(SARG_WMTS, "?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=", sarg_camada(var),
         "&STYLE=", SARG_ESTILO[[var]], "&TILEMATRIXSET=EPSG:3857&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}",
         "&FORMAT=image/png&TIME=", format(data, "%Y-%m-%d"), "T00:00:00Z")
}

## Valor do indice e da mascara num ponto (clique no mapa). Pixel nativo de 0,01°.
sarg_consultar_ponto <- function(lat, lon, data, z = 10) {
  n <- 2^z
  x <- (lon + 180) / 360 * n
  y <- (1 - asinh(tan(lat * pi / 180)) / pi) / 2 * n
  base <- list(SERVICE = "WMTS", REQUEST = "GetFeatureInfo", VERSION = "1.0.0", TILEMATRIXSET = "EPSG:3857",
               TILEMATRIX = z, TILEROW = floor(y), TILECOL = floor(x),
               I = min(255, floor((x %% 1) * 256)), J = min(255, floor((y %% 1) * 256)),
               INFOFORMAT = "application/json", TIME = paste0(format(data, "%Y-%m-%d"), "T00:00:00Z"))
  le <- function(var) {
    r <- tryCatch(httr::GET(SARG_WMTS, query = c(base, list(LAYER = sarg_camada(var), STYLE = SARG_ESTILO[[var]])),
                            httr::timeout(15)), error = function(e) NULL)
    if (is.null(r) || httr::status_code(r) != 200) return(NA)
    j <- tryCatch(jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE),
                  error = function(e) NULL)
    v <- j$features[[1]]$properties$value
    if (is.null(v)) NA else v
  }
  nfai <- suppressWarnings(as.numeric(le("nfai")))
  flag <- le("flag_nfai")
  cod  <- suppressWarnings(as.integer(sub(":.*$", "", as.character(flag))))
  ## Conferido no servico (02/12/2026): oceano sem algas tem NFAI = -0,5 e mascara 0;
  ## nuvem/terra/sem observacao tem NFAI vazio e mascara 1; valores acima de -0,5 = algas detectadas.
  situacao <- if (is.finite(nfai) && nfai > -0.5) "Algas flutuantes detectadas na média semanal"
              else if (identical(cod, 0L) || (is.finite(nfai) && nfai <= -0.5)) "Oceano sem algas detectadas"
              else if (identical(cod, 1L)) "Sem observação válida (nuvem, terra ou falha)"
              else "Sem resposta do serviço"
  list(nfai = nfai, flag = flag, situacao = situacao)
}

empty_sarg <- function() {
  data.frame(registrado_em = character(0), data_observacao = character(0), ilha = character(0),
             concelho_id = character(0), concelho = character(0), local = character(0),
             odor = character(0), fonte = character(0), descricao = character(0), stringsAsFactors = FALSE)
}
load_sarg <- function() {
  if (!file.exists(SARG_REG_FILE)) return(empty_sarg())
  tryCatch({
    x <- read.csv(SARG_REG_FILE, stringsAsFactors = FALSE, encoding = "UTF-8", colClasses = "character")
    cols <- names(empty_sarg())
    for (nm in cols) if (!nm %in% names(x)) x[[nm]] <- ""
    x[, cols, drop = FALSE]
  }, error = function(e) empty_sarg())
}
save_sarg <- function(x) tryCatch(write.csv(x, SARG_REG_FILE, row.names = FALSE, fileEncoding = "UTF-8"),
                                  error = function(e) NULL)

## =============================================================================
## VULNERABILIDADE — metodo do cliMAPAS-CV (INGT, 2025, secao 5.1.3, Tabela 3):
## variaveis do Censo (INE) em tres dimensoes (exposicao, sensibilidade, capacidade de adaptacao),
## normalizacao min-max (exposicao e sensibilidade aumentam; adaptacao diminui a vulnerabilidade)
## e pesos pelo metodo da entropia (mais peso a variavel que mais diferencia os territorios).
## O INGT calculou por zona/bairro; aqui o mesmo metodo e aplicado aos 22 concelhos com os dados
## publicados pelo INE por concelho. Resultado relativo: compara concelhos entre si.
## =============================================================================
VULN_VARS <- tribble(
  ~var,                               ~rotulo,                                                         ~dimensao,                 ~sentido, ~fonte,
  "n_edificacoes",                    "Nº de edificações (habitadas)",                                 "Exposição",               1,  "Parque habitacional, Tab. 21",
  "n_habitantes",                     "Nº de habitantes",                                              "Exposição",               1,  "Quadros por concelho, Tab. 1",
  "pct_sem_revestimento",             "% de edifícios sem revestimento (pedra ou bloco à vista)",      "Sensibilidade",           1,  "Parque habitacional, Tab. 9",
  "pct_materiais_pouco_resistentes",  "% de edifícios com cobertura de palha, bidão ou outro material", "Sensibilidade",          1,  "Parque habitacional, Tab. 10",
  "pct_mau_estado",                   "% de edifícios com grandes reparações ou muito degradados",     "Sensibilidade",           1,  "Parque habitacional, Tab. 11",
  "pct_alojamentos_improvisados",     "% de alojamentos em barraca, contentor ou improvisados",        "Sensibilidade",           1,  "Parque habitacional, Tab. 14",
  "pct_edificacoes_moradia",          "% de edificações utilizadas como moradia",                      "Sensibilidade",           1,  "não publicado por concelho",
  "pct_sem_chuveiro",                 "% de alojamentos sem banho ou duche",                           "Sensibilidade",           1,  "Parque habitacional, Tab. 17",
  "pct_sem_saneamento",               "% de alojamentos sem sanita ou latrina",                        "Sensibilidade",           1,  "Parque habitacional, Tab. 17",
  "pct_sem_cozinha",                  "% de alojamentos sem cozinha",                                  "Sensibilidade",           1,  "Parque habitacional, Tab. 17",
  "pct_mulheres",                     "% de mulheres",                                                 "Sensibilidade",           1,  "Quadros por concelho, Tab. 1",
  "taxa_dependencia",                 "Taxa de dependência ((0-14 + 65+) / 15-64 × 100)",              "Sensibilidade",           1,  "Quadros por concelho, Tab. 1",
  "pct_analfabeta",                   "% que não sabe ler nem escrever (6+ anos)",                     "Sensibilidade",           1,  "Quadros por concelho, Tab. 7",
  "pct_deficiencia",                  "% da população com deficiência (5+ anos)",                      "Sensibilidade",           1,  "Quadros por concelho, Tab. 45",
  "pct_emprego_baixa_qualif",         "% da população com empregos de baixa qualificação",             "Sensibilidade",           1,  "não publicado por concelho",
  "pct_eletricidade_publica",         "% de alojamentos com eletricidade",                             "Capacidade de adaptação", -1, "Parque habitacional, Tab. 17",
  "pct_ensino_sec_superior",          "% com ensino secundário ou superior (25+ anos)",                "Capacidade de adaptação", -1, "Quadros por concelho, Tab. 9",
  "pct_emprego_alta_qualif",          "% da população com empregos altamente qualificados",            "Capacidade de adaptação", -1, "não publicado por concelho"
)
VULN_CURTO <- c(n_edificacoes = "Edifícios", n_habitantes = "Habitantes", pct_sem_revestimento = "Sem reboco",
                pct_materiais_pouco_resistentes = "Cobertura precária", pct_mau_estado = "Mau estado",
                pct_alojamentos_improvisados = "Improvisados", pct_sem_chuveiro = "Sem banho", pct_sem_saneamento = "Sem sanita",
                pct_sem_cozinha = "Sem cozinha", pct_mulheres = "Mulheres", taxa_dependencia = "Dependência",
                pct_analfabeta = "Analfabetismo", pct_deficiencia = "Deficiência", pct_eletricidade_publica = "Sem eletricidade*",
                pct_ensino_sec_superior = "Pouca escolaridade*")
VULN_CLASSES <- c("Muito baixa", "Baixa", "Média", "Alta", "Muito alta")
VULN_COR <- c("Muito baixa" = "#EDE7F6", "Baixa" = "#C5B3E6", "Média" = "#9575CD", "Alta" = "#5E35B1", "Muito alta" = "#311B92")
VULN_TXT <- c("Muito baixa" = "#311B92", "Baixa" = "#311B92", "Média" = "#ffffff", "Alta" = "#ffffff", "Muito alta" = "#ffffff")

## Variaveis do indice calculadas a partir do Censo 2021 (dados embutidos em CENSO2021)
vuln_dados <- function() {
  c21 <- as.data.frame(CENSO2021)
  data.frame(id = c21$id,
             n_edificacoes = c21$edificios,
             n_habitantes = c21$pop,
             pct_sem_revestimento = c21$pct_sem_revest,
             pct_materiais_pouco_resistentes = c21$pct_cobertura_precaria,
             pct_mau_estado = c21$pct_mau_estado,
             pct_alojamentos_improvisados = c21$pct_improvisado,
             pct_sem_chuveiro = c21$pct_sem_banho,
             pct_sem_saneamento = c21$pct_sem_sanita,
             pct_sem_cozinha = c21$pct_sem_cozinha,
             pct_mulheres = round(c21$mulheres / c21$pop * 100, 2),
             taxa_dependencia = round((c21$a014 + c21$a65) / c21$a1564 * 100, 2),
             pct_analfabeta = round(c21$lit_nao / c21$lit_tot * 100, 2),
             pct_deficiencia = round(c21$def_com / c21$def_tot * 100, 2),
             pct_eletricidade_publica = c21$pct_eletricidade,
             pct_ensino_sec_superior = round(c21$ed25_sec / c21$ed25_tot * 100, 2),
             stringsAsFactors = FALSE)
}

## Indice de vulnerabilidade por entropia. Variaveis sem dado em algum concelho ou sem
## variacao entre concelhos ficam de fora (e sao listadas).
calcular_vulnerabilidade <- function(dados) {
  if (is.null(dados) || !"id" %in% names(dados)) return(NULL)
  d <- merge(data.frame(id = CONCELHOS$id, stringsAsFactors = FALSE), dados, by = "id", all.x = TRUE, sort = FALSE)
  d <- d[match(CONCELHOS$id, d$id), ]
  usadas <- character(0); fora <- character(0); Y <- list()
  for (k in seq_len(nrow(VULN_VARS))) {
    v <- VULN_VARS$var[k]
    x <- if (v %in% names(d)) suppressWarnings(as.numeric(gsub(",", ".", d[[v]]))) else rep(NA_real_, nrow(d))
    if (any(!is.finite(x))) { fora <- c(fora, paste0(VULN_VARS$rotulo[k], " (", VULN_VARS$fonte[k], ")")); next }
    if (diff(range(x)) == 0) { fora <- c(fora, paste0(VULN_VARS$rotulo[k], " (sem variação)")); next }
    y <- (x - min(x)) / (max(x) - min(x))
    if (VULN_VARS$sentido[k] < 0) y <- 1 - y
    Y[[v]] <- y; usadas <- c(usadas, v)
  }
  if (length(usadas) < 3) return(list(ok = FALSE, fora = fora, usadas = usadas))
  Y <- as.data.frame(Y)
  n <- nrow(Y)
  ## Metodo da entropia: p = y / soma(y); e = -soma(p ln p) / ln(n); peso = (1 - e) / soma(1 - e)
  e <- vapply(Y, function(y) {
    p <- (y + 1e-9) / sum(y + 1e-9)
    -sum(p * log(p)) / log(n)
  }, numeric(1))
  w <- (1 - e) / sum(1 - e)
  V <- as.numeric(as.matrix(Y) %*% w)
  dim_de <- VULN_VARS$dimensao[match(usadas, VULN_VARS$var)]
  sub_dim <- function(dm) {
    s <- usadas[dim_de == dm]
    if (!length(s)) return(rep(NA_real_, n))
    as.numeric(as.matrix(Y[, s, drop = FALSE]) %*% (w[s] / sum(w[s])))
  }
  ## contribuicao de cada dimensao para o indice (soma das partes = indice)
  contrib <- vapply(c("Exposição", "Sensibilidade", "Capacidade de adaptação"), function(dm) {
    sv <- usadas[dim_de == dm]
    if (!length(sv)) return(rep(0, n))
    as.numeric(as.matrix(Y[, sv, drop = FALSE]) %*% w[sv])
  }, numeric(n))
  rk <- rank(V, ties.method = "min")
  classe <- VULN_CLASSES[pmin(5, ceiling(rk * 5 / n))]
  list(ok = TRUE, usadas = usadas, fora = fora, Y = cbind(id = CONCELHOS$id, Y), contrib = contrib,
       pesos = data.frame(variavel = VULN_VARS$rotulo[match(usadas, VULN_VARS$var)], dimensao = dim_de,
                          peso = round(w, 4), stringsAsFactors = FALSE),
       tab = data.frame(id = CONCELHOS$id, concelho = CONCELHOS$unidade, ilha = CONCELHOS$ilha,
                        indice = round(V, 3), exposicao = round(sub_dim("Exposição"), 3),
                        sensibilidade = round(sub_dim("Sensibilidade"), 3),
                        adaptacao_inv = round(sub_dim("Capacidade de adaptação"), 3),
                        classe = classe, stringsAsFactors = FALSE))
}

## =============================================================================
## CLIMA E SAUDE — ligacao entre os eventos do painel e os agravos sensiveis ao clima.
## Conteudo com fonte (PNASMC 2023-2027; CCDR Banco Mundial 2025; OMS; EPA; ANSES).
## O painel NAO recebe dados de notificacao: a vigilancia dos agravos fica com o INSP.
## =============================================================================
CLIMA_SAUDE <- list(
  calor = list(
    efeitos = "Insolação e exaustão pelo calor; agravamento de doenças cardiovasculares, respiratórias e renais, diabetes e saúde mental. O calor noturno impede a recuperação do organismo e está associado a aumento da mortalidade.",
    grupos = "Idosos, bebês e crianças, gestantes, trabalhadores ao ar livre e pessoas com doenças crônicas.",
    vigiar = "Atendimentos por causas relacionadas ao calor; óbitos; ondas de calor estão entre os agravos do sistema de alerta precoce previsto no PNASMC (ação 4.2).",
    fontes = "OMS — Heat and health (nota descritiva) · Estudo multicêntrico MCC sobre noites quentes, 178 localidades em 44 países (Environ Int, 2025; doi:10.1016/j.envint.2025.109719) · PNASMC 2023–2027, ação 4.2."),
  ar = list(
    efeitos = "A poeira do Saara (bruma seca) e a poluição agravam doenças respiratórias como asma e DPOC; o efeito do calor e da poluição se soma.",
    grupos = "Pessoas com asma, DPOC ou doenças cardiovasculares; crianças e idosos.",
    vigiar = "Doenças respiratórias, que o PNASMC prioriza na vigilância das doenças sensíveis ao clima.",
    fontes = "PNASMC 2023–2027 (doenças respiratórias causadas pela bruma seca) · Banco Mundial, CCDR Cabo Verde (2025), seção 5.3.3 · OMS, Diretrizes de Qualidade do Ar (2021)."),
  chuva = list(
    efeitos = "Chuvas fortes e inundações podem contaminar o abastecimento de água (cólera e outras diarreias) e deixar água parada que favorece mosquitos (dengue, zika, paludismo). Há também lesões e desalojamento por eventos extremos.",
    grupos = "Moradores de áreas sujeitas a cheias, sem saneamento ou com moradias frágeis.",
    vigiar = "Diarreias; dengue e outras arboviroses (o aumento de dengue no fim de 2023 e no 1º semestre de 2024 foi associado a mais mosquitos); risco de reintrodução do paludismo, apesar da certificação de eliminação.",
    fontes = "Banco Mundial, CCDR Cabo Verde (2025), seção 5.3.3 · PNASMC 2023–2027."),
  incendio = list(
    efeitos = "A fumaça de queimadas irrita as vias respiratórias e pode agravar doenças respiratórias e cardiovasculares.",
    grupos = "Pessoas com asma, DPOC ou doenças cardiovasculares; crianças; idosos; combatentes do fogo.",
    vigiar = "Atendimentos respiratórios nos concelhos próximos aos focos.",
    fontes = "OMS — Wildfires (tema de saúde)."),
  umidade = list(
    efeitos = "Sem associação validada para Cabo Verde. Acompanhar junto com o calor e a poeira.",
    grupos = "—",
    vigiar = "—",
    fontes = "Não há limiar nem estudo local; mantido só como informação."),
  sargaco = list(
    efeitos = "A decomposição do sargaço na praia libera gás sulfídrico (H₂S) e amônia, geralmente após cerca de 48 h encalhado: irritação dos olhos e das vias aéreas, náusea, dor de cabeça e tontura. Pequenos organismos no sargaço podem irritar a pele.",
    grupos = "Crianças, idosos, gestantes, pessoas com asma ou doenças crônicas e trabalhadores da limpeza das praias.",
    vigiar = "Queixas respiratórias, oculares e neurológicas em quem vive ou trabalha perto de praias com encalhe; denúncias de odor.",
    fontes = "EPA (EUA) — Sargassum Inundation Events: impacts on human health · ANSES (França) — medidas imediatas para limitar a exposição de trabalhadores e moradores · Florida Department of Health — Sargassum.")
)

ORIENTACOES_SARGACO <- c(
  "Não manusear o sargaço sem luvas e botas; afastar crianças das algas acumuladas.",
  "Quem tem asma ou outra doença respiratória deve evitar ou reduzir o tempo na praia com algas em decomposição e manter janelas fechadas se morar perto.",
  "Trabalhadores da limpeza: luvas, botas e máscara com filtro para gases quando o H₂S passar de 10 ppm (recomendação da ANSES).",
  "Procurar atendimento em caso de falta de ar, dor de cabeça forte, náusea ou tontura após exposição ao odor."
)

## Indice calculado uma vez, ao iniciar o painel (dados fixos do Censo 2021)
VULN <- calcular_vulnerabilidade(vuln_dados())

## =============================================================================
## Graficos simples em SVG e escalas de cor (sem pacotes extras)
## =============================================================================
ESCALA_CALOR <- c("#FFF7EC", "#FDD49E", "#FC8D59", "#D7301F", "#7F0000")
escala_cor <- function(v, cores = ESCALA_CALOR) {
  f <- grDevices::colorRamp(cores)
  vapply(v, function(x) {
    if (!is.finite(x)) return("#E5E7EB")
    m <- f(min(1, max(0, x)))
    grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
  }, character(1), USE.NAMES = FALSE)
}
## Texto branco em fundo escuro, escuro em fundo claro
cor_texto <- function(hex) vapply(hex, function(h) {
  m <- grDevices::col2rgb(h)
  if (sum(m * c(0.299, 0.587, 0.114)) < 140) "#ffffff" else "#1E293B"
}, character(1), USE.NAMES = FALSE)
## Posicao relativa entre os concelhos (0 = menor, 1 = maior)
pos_rel <- function(x) { r <- rank(x, na.last = "keep", ties.method = "average"); (r - 1) / max(1, sum(is.finite(x)) - 1) }

## Barras horizontais (empilhadas se seg tiver mais de uma coluna).
## cores: um vetor (uma cor por coluna) ou uma matriz n x k (uma cor por barra).
svg_barras <- function(rotulos, seg, cores, textos = NULL, legenda = NULL, w = 760, linha = 22, xmax = NULL, ml = 210, mr = 120) {
  seg <- as.matrix(seg); seg[!is.finite(seg)] <- 0
  n <- nrow(seg); k <- ncol(seg)
  mt <- if (length(legenda)) 30 else 8; mb <- 26
  h <- mt + mb + n * linha
  tot <- rowSums(seg)
  if (is.null(xmax) || !is.finite(xmax) || xmax <= 0) xmax <- max(tot, na.rm = TRUE)
  if (!is.finite(xmax) || xmax <= 0) xmax <- 1
  xt <- pretty(c(0, xmax), 5); xmax <- max(xt)
  sx <- function(v) ml + v / xmax * (w - ml - mr)
  f <- function(v) sprintf("%.1f", v)
  el <- character(0)
  for (t in xt) el <- c(el,
    sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="#E3E8EE"/>', f(sx(t)), f(sx(t)), f(mt), f(h - mb)),
    sprintf('<text x="%s" y="%s" text-anchor="middle" font-size="11" fill="#475569">%s</text>', f(sx(t)), f(h - mb + 15),
            format(t, decimal.mark = ",", big.mark = ".", trim = TRUE)))
  for (i in seq_len(n)) {
    y <- mt + (i - 1) * linha + 3; hh <- linha - 6; x0 <- 0
    el <- c(el, sprintf('<text x="%s" y="%s" text-anchor="end" font-size="12" fill="#1E293B">%s</text>',
                        f(ml - 8), f(y + hh / 2 + 4), htmltools::htmlEscape(rotulos[i])))
    for (j in seq_len(k)) {
      v <- seg[i, j]; if (v <= 0) next
      cor <- if (is.matrix(cores)) cores[i, j] else cores[j]
      el <- c(el, sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="%s" rx="2"/>',
                          f(sx(x0)), f(y), f(max(1, sx(x0 + v) - sx(x0))), f(hh), cor))
      x0 <- x0 + v
    }
    if (!is.null(textos)) el <- c(el, sprintf('<text x="%s" y="%s" font-size="12" font-weight="700" fill="#1E293B">%s</text>',
                                              f(sx(tot[i]) + 6), f(y + hh / 2 + 4), htmltools::htmlEscape(textos[i])))
  }
  px <- ml
  for (lg in legenda) {
    el <- c(el, sprintf('<rect x="%s" y="8" width="16" height="12" rx="2" fill="%s"/>', f(px), lg$cor),
            sprintf('<text x="%s" y="18" font-size="12" fill="#1E293B">%s</text>', f(px + 22), lg$rot))
    px <- px + 30 + 7 * nchar(lg$rot)
  }
  HTML(sprintf('<svg viewBox="0 0 %d %d" width="100%%" style="display:block;max-width:1000px;margin:0 auto;font-family:inherit">%s</svg>',
               as.integer(w), as.integer(ceiling(h)), paste(el, collapse = "")))
}

## Legenda da escala de cor dos mapas de calor
legenda_escala <- function(esq = "menor", dir = "maior") {
  div(class = "hm-leg", tags$span(esq), lapply(seq(0, 1, length.out = 5), function(x) tags$i(style = sprintf("background:%s;", escala_cor(x)))),
      tags$span(dir))
}

## =============================================================================
## UTCI com sol (Brode et al., 2012)
## =============================================================================
UTCI_SOL_KD <- 0.85
UTCI_SOL_KU <- 0.97
UTCI_SOL_C <- 1.0
UTCI_SOL_ALBEDO <- 0.2
.SIGMA_SB <- 5.670374e-8

.pressao_vapor_hpa <- function(t_c, ur_pct) {
  ur <- pmin(pmax(ur_pct, 1), 100)
  6.112 * exp(17.62 * t_c / (243.12 + t_c)) * ur / 100
}

elevacao_solar_graus <- function(latitude, longitude, instante_utc) {
  doy <- as.numeric(format(instante_utc, "%j", tz = "UTC"))
  hr <- as.numeric(format(instante_utc, "%H", tz = "UTC")) + as.numeric(format(instante_utc, "%M", tz = "UTC")) / 60
  g <- 2 * pi / 365 * (doy - 1 + (hr - 12) / 24)
  eqt <- 229.18 * (0.000075 + 0.001868 * cos(g) - 0.032077 * sin(g) - 0.014615 * cos(2 * g) - 0.040849 * sin(2 * g))
  dec <- 0.006918 - 0.399912 * cos(g) + 0.070257 * sin(g) - 0.006758 * cos(2 * g) +
    0.000907 * sin(2 * g) - 0.002697 * cos(3 * g) + 0.00148 * sin(3 * g)
  ha <- ((hr * 60 + eqt + 4 * longitude) / 4 - 180) * pi / 180
  la <- latitude * pi / 180
  cz <- sin(la) * sin(dec) + cos(la) * cos(dec) * cos(ha)
  asin(pmin(pmax(cz, -1), 1)) * 180 / pi
}

calcular_utci_com_sol <- function(temperatura_c, umidade_pct, vento_kmh,
                                  radiacao_total, radiacao_difusa, radiacao_direta_normal, elevacao) {
  tk <- temperatura_c + 273.15
  onda_longa_ceu <- UTCI_SOL_KD * .SIGMA_SB * tk^4
  onda_longa_solo <- UTCI_SOL_KU * .SIGMA_SB * (tk + UTCI_SOL_C * radiacao_total / 100)^4
  g <- pmin(pmax(elevacao, 0), 90)
  fp <- 0.308 * cos(g * (0.998 - g / 50000) * pi / 180)
  direta <- ifelse(elevacao > 0, radiacao_direta_normal, 0)
  tmrt <- ((1 / .SIGMA_SB) * (0.5 * onda_longa_ceu + 0.5 * onda_longa_solo +
            (0.7 / 0.97) * (0.5 * radiacao_difusa + 0.5 * UTCI_SOL_ALBEDO * radiacao_total + fp * direta)))^0.25 - 273.15
  utci_polinomio(t2m = temperatura_c, mrt = tmrt, va = pmin(pmax(vento_kmh / 3.6, 0.5), 17),
                 wvp = .pressao_vapor_hpa(temperatura_c, umidade_pct) / 10)
}

## Polinomio oficial do UTCI (Brode et al. 2012), sem alteracoes.
utci_polinomio <- function(t2m, mrt, va, wvp) {
  # t2m e mrt em °C, va em m/s, wvp em kPa. Devolve UTCI em °C.
  e_mrt <- mrt - t2m

  t2m2 <- t2m * t2m
  t2m3 <- t2m2 * t2m
  t2m4 <- t2m3 * t2m
  t2m5 <- t2m4 * t2m
  t2m6 <- t2m5 * t2m
  va2 <- va * va
  va3 <- va2 * va
  va4 <- va3 * va
  va5 <- va4 * va
  va6 <- va5 * va
  e_mrt2 <- e_mrt * e_mrt
  e_mrt3 <- e_mrt2 * e_mrt
  e_mrt4 <- e_mrt3 * e_mrt
  e_mrt5 <- e_mrt4 * e_mrt
  e_mrt6 <- e_mrt5 * e_mrt
  wvp2 <- wvp * wvp
  wvp3 <- wvp2 * wvp
  wvp4 <- wvp3 * wvp
  wvp5 <- wvp4 * wvp
  wvp6 <- wvp5 * wvp
  varh2 <- va * wvp2
  va2_rh <- va2 * wvp
  va2_e_mrt <- va2 * e_mrt
  e_mrt_rh <- e_mrt * wvp
  e_mrt_rh2 <- e_mrt * wvp2
  e_mrt2_rh <- e_mrt2 * wvp
  e_mrt2_rh2 <- e_mrt2 * wvp2
  e_mrt_rh3 <- e_mrt * wvp3
  va_e_mrt <- va * e_mrt
  va_e_mrt2 <- va * e_mrt2
  va_rh <- va * wvp
  t2m_va <- t2m * va
  e_mrt3_rh <- e_mrt3 * wvp
  e_mrt4_rh <- e_mrt4 * wvp
  utci <- (
      t2m
      + 6.07562052e-01
      + -2.27712343e-02 * t2m
      + 8.06470249e-04 * t2m2
      + -1.54271372e-04 * t2m3
      + -3.24651735e-06 * t2m4
      + 7.32602852e-08 * t2m5
      + 1.35959073e-09 * t2m6
      + -2.25836520e00 * va
      + 8.80326035e-02 * t2m * va
      + 2.16844454e-03 * t2m2 * va
      + -1.53347087e-05 * t2m3 * va
      + -5.72983704e-07 * t2m4 * va
      + -2.55090145e-09 * t2m5 * va
      + -7.51269505e-01 * va2
      + -4.08350271e-03 * t2m * va2
      + -5.21670675e-05 * t2m2 * va2
      + 1.94544667e-06 * t2m3 * va2
      + 1.14099531e-08 * t2m4 * va2
      + 1.58137256e-01 * va3
      + -6.57263143e-05 * t2m * va3
      + 2.22697524e-07 * t2m2 * va3
      + -4.16117031e-08 * t2m3 * va3
      + -1.27762753e-02 * va4
      + 9.66891875e-06 * t2m * va4
      + 2.52785852e-09 * t2m2 * va4
      + 4.56306672e-04 * va5
      + -1.74202546e-07 * t2m * va5
      + -5.91491269e-06 * va6
      + 3.98374029e-01 * e_mrt
      + 1.83945314e-04 * t2m * e_mrt
      + -1.73754510e-04 * t2m2 * e_mrt
      + -7.60781159e-07 * t2m3 * e_mrt
      + 3.77830287e-08 * t2m4 * e_mrt
      + 5.43079673e-10 * t2m5 * e_mrt
      + -2.00518269e-02 * va_e_mrt
      + 8.92859837e-04 * t2m * va_e_mrt
      + 3.45433048e-06 * t2m2 * va_e_mrt
      + -3.77925774e-07 * t2m3 * va_e_mrt
      + -1.69699377e-09 * t2m4 * va_e_mrt
      + 1.69992415e-04 * va2_e_mrt
      + -4.99204314e-05 * t2m * va2_e_mrt
      + 2.47417178e-07 * t2m2 * va2_e_mrt
      + 1.07596466e-08 * t2m3 * va2_e_mrt
      + 8.49242932e-05 * va3 * e_mrt
      + 1.35191328e-06 * t2m * va3 * e_mrt
      + -6.21531254e-09 * t2m2 * va3 * e_mrt
      + -4.99410301e-06 * va4 * e_mrt
      + -1.89489258e-08 * t2m * va4 * e_mrt
      + 8.15300114e-08 * va5 * e_mrt
      + 7.55043090e-04 * e_mrt2
      + -5.65095215e-05 * t2m * e_mrt2
      + -4.52166564e-07 * t2m2 * e_mrt2
      + 2.46688878e-08 * t2m3 * e_mrt2
      + 2.42674348e-10 * t2m4 * e_mrt2
      + 1.54547250e-04 * va_e_mrt2
      + 5.24110970e-06 * t2m * va_e_mrt2
      + -8.75874982e-08 * t2m2 * va_e_mrt2
      + -1.50743064e-09 * t2m3 * va_e_mrt2
      + -1.56236307e-05 * va2 * e_mrt2
      + -1.33895614e-07 * t2m * va2 * e_mrt2
      + 2.49709824e-09 * t2m2 * va2 * e_mrt2
      + 6.51711721e-07 * va3 * e_mrt2
      + 1.94960053e-09 * t2m * va3 * e_mrt2
      + -1.00361113e-08 * va4 * e_mrt2
      + -1.21206673e-05 * e_mrt3
      + -2.18203660e-07 * t2m * e_mrt3
      + 7.51269482e-09 * t2m2 * e_mrt3
      + 9.79063848e-11 * t2m3 * e_mrt3
      + 1.25006734e-06 * va * e_mrt3
      + -1.81584736e-09 * t2m_va * e_mrt3
      + -3.52197671e-10 * t2m2 * va * e_mrt3
      + -3.36514630e-08 * va2 * e_mrt3
      + 1.35908359e-10 * t2m * va2 * e_mrt3
      + 4.17032620e-10 * va3 * e_mrt3
      + -1.30369025e-09 * e_mrt4
      + 4.13908461e-10 * t2m * e_mrt4
      + 9.22652254e-12 * t2m2 * e_mrt4
      + -5.08220384e-09 * va * e_mrt4
      + -2.24730961e-11 * t2m_va * e_mrt4
      + 1.17139133e-10 * va2 * e_mrt4
      + 6.62154879e-10 * e_mrt5
      + 4.03863260e-13 * t2m * e_mrt5
      + 1.95087203e-12 * va * e_mrt5
      + -4.73602469e-12 * e_mrt6
      + 5.12733497e00 * wvp
      + -3.12788561e-01 * t2m * wvp
      + -1.96701861e-02 * t2m2 * wvp
      + 9.99690870e-04 * t2m3 * wvp
      + 9.51738512e-06 * t2m4 * wvp
      + -4.66426341e-07 * t2m5 * wvp
      + 5.48050612e-01 * va_rh
      + -3.30552823e-03 * t2m * va_rh
      + -1.64119440e-03 * t2m2 * va_rh
      + -5.16670694e-06 * t2m3 * va_rh
      + 9.52692432e-07 * t2m4 * va_rh
      + -4.29223622e-02 * va2_rh
      + 5.00845667e-03 * t2m * va2_rh
      + 1.00601257e-06 * t2m2 * va2_rh
      + -1.81748644e-06 * t2m3 * va2_rh
      + -1.25813502e-03 * va3 * wvp
      + -1.79330391e-04 * t2m * va3 * wvp
      + 2.34994441e-06 * t2m2 * va3 * wvp
      + 1.29735808e-04 * va4 * wvp
      + 1.29064870e-06 * t2m * va4 * wvp
      + -2.28558686e-06 * va5 * wvp
      + -3.69476348e-02 * e_mrt_rh
      + 1.62325322e-03 * t2m * e_mrt_rh
      + -3.14279680e-05 * t2m2 * e_mrt_rh
      + 2.59835559e-06 * t2m3 * e_mrt_rh
      + -4.77136523e-08 * t2m4 * e_mrt_rh
      + 8.64203390e-03 * va * e_mrt_rh
      + -6.87405181e-04 * t2m_va * e_mrt_rh
      + -9.13863872e-06 * t2m2 * va * e_mrt_rh
      + 5.15916806e-07 * t2m3 * va * e_mrt_rh
      + -3.59217476e-05 * va2 * e_mrt_rh
      + 3.28696511e-05 * t2m * va2 * e_mrt_rh
      + -7.10542454e-07 * t2m2 * va2 * e_mrt_rh
      + -1.24382300e-05 * va3 * e_mrt_rh
      + -7.38584400e-09 * t2m * va3 * e_mrt_rh
      + 2.20609296e-07 * va4 * e_mrt_rh
      + -7.32469180e-04 * e_mrt2_rh
      + -1.87381964e-05 * t2m * e_mrt2_rh
      + 4.80925239e-06 * t2m2 * e_mrt2_rh
      + -8.75492040e-08 * t2m3 * e_mrt2_rh
      + 2.77862930e-05 * va * e_mrt2_rh
      + -5.06004592e-06 * t2m_va * e_mrt2_rh
      + 1.14325367e-07 * t2m2 * va * e_mrt2_rh
      + 2.53016723e-06 * va2 * e_mrt2_rh
      + -1.72857035e-08 * t2m * va2 * e_mrt2_rh
      + -3.95079398e-08 * va3 * e_mrt2_rh
      + -3.59413173e-07 * e_mrt3_rh
      + 7.04388046e-07 * t2m * e_mrt3_rh
      + -1.89309167e-08 * t2m2 * e_mrt3_rh
      + -4.79768731e-07 * va * e_mrt3_rh
      + 7.96079978e-09 * t2m_va * e_mrt3_rh
      + 1.62897058e-09 * va2 * e_mrt3_rh
      + 3.94367674e-08 * e_mrt4_rh
      + -1.18566247e-09 * t2m * e_mrt4_rh
      + 3.34678041e-10 * va * e_mrt4_rh
      + -1.15606447e-10 * e_mrt5 * wvp
      + -2.80626406e00 * wvp2
      + 5.48712484e-01 * t2m * wvp2
      + -3.99428410e-03 * t2m2 * wvp2
      + -9.54009191e-04 * t2m3 * wvp2
      + 1.93090978e-05 * t2m4 * wvp2
      + -3.08806365e-01 * varh2
      + 1.16952364e-02 * t2m * varh2
      + 4.95271903e-04 * t2m2 * varh2
      + -1.90710882e-05 * t2m3 * varh2
      + 2.10787756e-03 * va2 * wvp2
      + -6.98445738e-04 * t2m * va2 * wvp2
      + 2.30109073e-05 * t2m2 * va2 * wvp2
      + 4.17856590e-04 * va3 * wvp2
      + -1.27043871e-05 * t2m * va3 * wvp2
      + -3.04620472e-06 * va4 * wvp2
      + 5.14507424e-02 * e_mrt_rh2
      + -4.32510997e-03 * t2m * e_mrt_rh2
      + 8.99281156e-05 * t2m2 * e_mrt_rh2
      + -7.14663943e-07 * t2m3 * e_mrt_rh2
      + -2.66016305e-04 * va * e_mrt_rh2
      + 2.63789586e-04 * t2m_va * e_mrt_rh2
      + -7.01199003e-06 * t2m2 * va * e_mrt_rh2
      + -1.06823306e-04 * va2 * e_mrt_rh2
      + 3.61341136e-06 * t2m * va2 * e_mrt_rh2
      + 2.29748967e-07 * va3 * e_mrt_rh2
      + 3.04788893e-04 * e_mrt2_rh2
      + -6.42070836e-05 * t2m * e_mrt2_rh2
      + 1.16257971e-06 * t2m2 * e_mrt2_rh2
      + 7.68023384e-06 * va * e_mrt2_rh2
      + -5.47446896e-07 * t2m_va * e_mrt2_rh2
      + -3.59937910e-08 * va2 * e_mrt2_rh2
      + -4.36497725e-06 * e_mrt3 * wvp2
      + 1.68737969e-07 * t2m * e_mrt3 * wvp2
      + 2.67489271e-08 * va * e_mrt3 * wvp2
      + 3.23926897e-09 * e_mrt4 * wvp2
      + -3.53874123e-02 * wvp3
      + -2.21201190e-01 * t2m * wvp3
      + 1.55126038e-02 * t2m2 * wvp3
      + -2.63917279e-04 * t2m3 * wvp3
      + 4.53433455e-02 * va * wvp3
      + -4.32943862e-03 * t2m_va * wvp3
      + 1.45389826e-04 * t2m2 * va * wvp3
      + 2.17508610e-04 * va2 * wvp3
      + -6.66724702e-05 * t2m * va2 * wvp3
      + 3.33217140e-05 * va3 * wvp3
      + -2.26921615e-03 * e_mrt_rh3
      + 3.80261982e-04 * t2m * e_mrt_rh3
      + -5.45314314e-09 * t2m2 * e_mrt_rh3
      + -7.96355448e-04 * va * e_mrt_rh3
      + 2.53458034e-05 * t2m_va * e_mrt_rh3
      + -6.31223658e-06 * va2 * e_mrt_rh3
      + 3.02122035e-04 * e_mrt2 * wvp3
      + -4.77403547e-06 * t2m * e_mrt2 * wvp3
      + 1.73825715e-06 * va * e_mrt2 * wvp3
      + -4.09087898e-07 * e_mrt3 * wvp3
      + 6.14155345e-01 * wvp4
      + -6.16755931e-02 * t2m * wvp4
      + 1.33374846e-03 * t2m2 * wvp4
      + 3.55375387e-03 * va * wvp4
      + -5.13027851e-04 * t2m_va * wvp4
      + 1.02449757e-04 * va2 * wvp4
      + -1.48526421e-03 * e_mrt * wvp4
      + -4.11469183e-05 * t2m * e_mrt * wvp4
      + -6.80434415e-06 * va * e_mrt * wvp4
      + -9.77675906e-06 * e_mrt2 * wvp4
      + 8.82773108e-02 * wvp5
      + -3.01859306e-03 * t2m * wvp5
      + 1.04452989e-03 * va * wvp5
      + 2.47090539e-04 * e_mrt * wvp5
      + 1.48348065e-03 * wvp6
  )

  utci
}
## =============================================================================
## Graficos em SVG (desenhados direto em HTML, sem renderPlot)
## =============================================================================
svg_painel <- function(x, series = list(), barras = NULL, ylim = NULL, xticks = NULL, xlabs = NULL,
                       ylab = "", hlines = list(), vline = NULL, legenda = list(), w = 720, h = 210) {
  ml <- 58; mr <- 20; mt <- if (length(legenda)) 30 else 12; mb <- 30
  ys <- c(unlist(lapply(series, function(s) s$y)), if (!is.null(barras)) c(0, barras$y),
          unlist(lapply(hlines, function(l) l$y)))
  ys <- ys[is.finite(ys)]
  if (is.null(ylim)) ylim <- if (length(ys)) range(ys) else c(0, 1)
  if (diff(ylim) == 0) ylim <- ylim + c(-1, 1)
  yt <- pretty(ylim, 5); ylim <- range(c(ylim, yt))
  xr <- range(x[is.finite(x)]); if (diff(xr) == 0) xr <- xr + c(-1, 1)
  sx <- function(v) ml + (v - xr[1]) / diff(xr) * (w - ml - mr)
  sy <- function(v) mt + (ylim[2] - v) / diff(ylim) * (h - mt - mb)
  f <- function(v) sprintf("%.1f", v)
  el <- character(0)
  for (t in yt) el <- c(el,
                        sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="#E3E8EE" stroke-width="1"/>', f(ml), f(w - mr), f(sy(t)), f(sy(t))),
                        sprintf('<text x="%s" y="%s" text-anchor="end" font-size="13" fill="#35424A">%s</text>',
                                f(ml - 7), f(sy(t) + 4), format(t, decimal.mark = ",", trim = TRUE)))
  el <- c(el, sprintf('<text transform="translate(16,%s) rotate(-90)" text-anchor="middle" font-size="13" font-weight="700" fill="#35424A">%s</text>',
                      f((mt + h - mb) / 2), ylab))
  if (length(xticks)) for (i in seq_along(xticks)) el <- c(el,
                                                           sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="#9AA5AE"/>', f(sx(xticks[i])), f(sx(xticks[i])), f(h - mb), f(h - mb + 5)),
                                                           sprintf('<text x="%s" y="%s" text-anchor="middle" font-size="12" fill="#35424A">%s</text>', f(sx(xticks[i])), f(h - mb + 19), xlabs[i]))
  if (!is.null(barras)) {
    bw <- 0.62 * (w - ml - mr) / max(1, length(x))
    for (i in seq_along(x)) if (is.finite(barras$y[i])) {
      y1 <- sy(max(0, barras$y[i])); y2 <- sy(min(0, barras$y[i]))
      el <- c(el, sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="%s" rx="2"/>',
                          f(sx(x[i]) - bw / 2), f(y1), f(bw), f(max(1, y2 - y1)), barras$cores[i]))
    }
    el <- c(el, sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="#7D8790" stroke-width="1.2"/>', f(ml), f(w - mr), f(sy(0)), f(sy(0))))
  }
  for (l in hlines) el <- c(el,
                            sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="%s" stroke-width="2" stroke-dasharray="7,5"/>', f(ml), f(w - mr), f(sy(l$y)), f(sy(l$y)), l$cor),
                            sprintf('<text x="%s" y="%s" text-anchor="end" font-size="12" font-weight="700" fill="%s">%s</text>', f(w - mr - 4), f(sy(l$y) - 5), l$cor, l$rot))
  caminho <- function(xv, yv) {
    ok <- is.finite(xv) & is.finite(yv); d <- character(0); novo <- TRUE
    for (i in seq_along(xv)) {
      if (!ok[i]) { novo <- TRUE; next }
      d <- c(d, paste0(if (novo) "M" else "L", f(sx(xv[i])), " ", f(sy(yv[i])))); novo <- FALSE
    }
    paste(d, collapse = " ")
  }
  for (s in series) {
    d <- caminho(x, s$y)
    if (nzchar(d)) el <- c(el, sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="%s" stroke-linejoin="round" stroke-linecap="round"%s/>',
                                       d, s$cor, s$lwd %||% 3, if (isTRUE(s$tracejado)) ' stroke-dasharray="8,6"' else ""))
    if (isTRUE(s$pontos)) for (i in seq_along(x)) if (is.finite(s$y[i]))
      el <- c(el, sprintf('<circle cx="%s" cy="%s" r="4" fill="%s"/>', f(sx(x[i])), f(sy(s$y[i])), s$cor))
  }
  if (!is.null(vline) && is.finite(vline$x) && vline$x >= xr[1] && vline$x <= xr[2]) el <- c(el,
                                                                                             sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="#4A555E" stroke-width="2" stroke-dasharray="3,4"/>', f(sx(vline$x)), f(sx(vline$x)), f(mt), f(h - mb)),
                                                                                             if (nzchar(vline$rot %||% "")) sprintf('<text x="%s" y="%s" font-size="12" fill="#4A555E">%s</text>', f(sx(vline$x) + 4), f(mt + 12), vline$rot))
  px <- ml
  for (lg in legenda) {
    el <- c(el,
            sprintf('<line x1="%s" x2="%s" y1="14" y2="14" stroke="%s" stroke-width="3"%s/>', f(px), f(px + 24), lg$cor,
                    if (isTRUE(lg$tracejado)) ' stroke-dasharray="6,4"' else ""),
            sprintf('<text x="%s" y="18" font-size="13" fill="#1c2b3a">%s</text>', f(px + 30), lg$rot))
    px <- px + 30 + 7.5 * nchar(lg$rot) + 22
  }
  el <- c(el, sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="none" stroke="#BFC7CE"/>', f(ml), f(mt), f(w - ml - mr), f(h - mt - mb)))
  HTML(sprintf('<svg viewBox="0 0 %d %d" width="100%%" style="display:block;font-family:inherit">%s</svg>',
               as.integer(w), as.integer(h), paste(el, collapse = "")))
}

## Grafico de pontos por ilha (dot plot): cada linha e um concelho; o segmento vai do menor ao maior
## valor da semana e o ponto marca o valor mais critico. Faixas alternadas separam as ilhas.
## Posicao ao longo de uma escala comum e a codificacao mais precisa (Cleveland e McGill, 1984).
## d precisa ter: rotulo, ilha, lo, hi, ponto, texto. ref = list(x, cor, rot) desenha uma linha tracejada.
svg_pontos_ilha <- function(d, cores_ilha, xlab = "", ref = NULL, w = 720, linha = 17) {
  ml <- 190; mr <- 120; mt <- 22; mb <- 40
  n <- nrow(d); h <- mt + mb + n * linha
  vals <- c(d$lo, d$hi, d$ponto, if (!is.null(ref)) ref$x); vals <- vals[is.finite(vals)]
  if (!length(vals)) return(div(class = "nota", "Sem dados suficientes para o gráfico."))
  xr <- range(vals); if (diff(xr) == 0) xr <- xr + c(-1, 1)
  xt <- pretty(xr, 6); xr <- range(c(xr, xt))
  sx <- function(v) ml + (v - xr[1]) / diff(xr) * (w - ml - mr)
  f <- function(v) sprintf("%.1f", v)
  yc <- function(i) mt + (i - 0.5) * linha
  el <- character(0)
  ## faixas alternadas por ilha
  ilhas <- unique(d$ilha)
  for (k in seq_along(ilhas)) if (k %% 2 == 1) {
    idx <- which(d$ilha == ilhas[k])
    el <- c(el, sprintf('<rect x="0" y="%s" width="%s" height="%s" fill="#F3F5F8"/>',
                        f(mt + (min(idx) - 1) * linha), f(w), f(length(idx) * linha)))
  }
  ## grade vertical e escala
  for (t in xt) el <- c(el,
    sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="#E3E8EE"/>', f(sx(t)), f(sx(t)), f(mt), f(h - mb)),
    sprintf('<text x="%s" y="%s" text-anchor="middle" font-size="12" fill="#35424A">%s</text>',
            f(sx(t)), f(h - mb + 16), format(t, decimal.mark = ",", trim = TRUE)))
  el <- c(el, sprintf('<text x="%s" y="%s" text-anchor="middle" font-size="12.5" font-weight="700" fill="#35424A">%s</text>',
                      f((ml + w - mr) / 2), f(h - 6), xlab))
  ## linha de referencia
  if (!is.null(ref) && is.finite(ref$x)) el <- c(el,
    sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="%s" stroke-width="2" stroke-dasharray="7,5"/>',
            f(sx(ref$x)), f(sx(ref$x)), f(mt), f(h - mb), ref$cor),
    sprintf('<text x="%s" y="%s" text-anchor="middle" font-size="12" font-weight="700" fill="%s">%s</text>',
            f(sx(ref$x)), f(mt - 7), ref$cor, ref$rot))
  ## uma linha por concelho
  for (i in seq_len(n)) {
    cor <- cores_ilha[[d$ilha[i]]]
    el <- c(el, sprintf('<text x="%s" y="%s" text-anchor="end" font-size="12" fill="#1c2b3a">%s</text>',
                        f(ml - 8), f(yc(i) + 4), d$rotulo[i]))
    if (is.finite(d$lo[i]) && is.finite(d$hi[i]))
      el <- c(el, sprintf('<line x1="%s" x2="%s" y1="%s" y2="%s" stroke="%s" stroke-width="4" stroke-linecap="round" opacity="0.45"/>',
                          f(sx(d$lo[i])), f(sx(d$hi[i])), f(yc(i)), f(yc(i)), cor))
    if (is.finite(d$ponto[i]))
      el <- c(el, sprintf('<circle cx="%s" cy="%s" r="5" fill="%s" stroke="#ffffff" stroke-width="1"/>',
                          f(sx(d$ponto[i])), f(yc(i)), cor))
    el <- c(el, sprintf('<text x="%s" y="%s" font-size="12" font-weight="700" fill="#1c2b3a">%s</text>',
                        f(w - mr + 10), f(yc(i) + 4), d$texto[i]))
  }
  el <- c(el, sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="none" stroke="#BFC7CE"/>',
                      f(ml), f(mt), f(w - ml - mr), f(h - mt - mb)))
  HTML(sprintf('<svg viewBox="0 0 %d %d" width="100%%" style="display:block;font-family:inherit">%s</svg>',
               as.integer(w), as.integer(ceiling(h)), paste(el, collapse = "")))
}

## =============================================================================
## Cache compartilhado entre sessoes (evita repetir consultas externas)
## =============================================================================
CACHE <- new.env()
com_cache <- function(chave, minutos, f) {
  ent <- CACHE[[chave]]
  if (!is.null(ent) && as.numeric(difftime(Sys.time(), ent$em, units = "mins")) < minutos) return(ent$valor)
  v <- f()
  assign(chave, list(valor = v, em = Sys.time()), envir = CACHE)
  v
}

obter_previsoes <- function() {
  out <- list()
  for (i in seq_len(nrow(CONCELHOS))) {
    u <- CONCELHOS[i, ]
    prev  <- tryCatch(fetch_previsao_unidade(u$lat, u$lon), error = function(e) { message("Previsão ", u$id, ": ", conditionMessage(e)); NULL })
    clima <- tryCatch(obter_climatologia(u$id, u$lat, u$lon, baixar = FALSE), error = function(e) { message("Clima ", u$id, ": ", conditionMessage(e)); NULL })
    if (!is.null(clima))
      clima$p10_ur <- tryCatch(obter_clima_ur(u$id, u$lat, u$lon, baixar = FALSE)$p10_ur, error = function(e) { message("Clima UR ", u$id, ": ", conditionMessage(e)); NULL })
    if (!is.null(prev) && !is.null(clima))
      clima$vies <- tryCatch(obter_vies(u$id, u$lat, u$lon, prev$diario,
                                         modelo = if (clima_e_era5(clima)) CLIM_MODELO else NULL), error = function(e) { message("Viés ", u$id, ": ", conditionMessage(e)); NULL })
    out[[u$id]] <- list(
      prev  = prev,
      cams  = tryCatch(fetch_cams_unidade(u$lat, u$lon), error = function(e) { message("CAMS ", u$id, ": ", conditionMessage(e)); NULL }),
      clima = clima
    )
  }
  out
}

## =============================================================================
## Logos
## =============================================================================
## Logos opcionais: coloque os arquivos em www/ (so aparecem se existirem).
## Topo (menu, Modo TV e cabecalho do boletim): Cabo Verde + INSP.
LOGOS_ARQUIVOS <- c("logo_cabo_verde.png", "logo_insp.png")
## Rodape, junto com a elaboracao: Sala de Situacao de Saude (SDS).
LOGO_SDS <- "logo_sds.png"
logos_ui <- function() {
  arquivos <- LOGOS_ARQUIVOS[file.exists(file.path("www", LOGOS_ARQUIVOS))]
  lapply(arquivos, function(f) tags$span(class = "logo-caixa", tags$img(src = f, alt = f)))
}
## Bloco "Elaboracao" com a logo da SDS (rodape da pagina e rodape do Modo TV)
elaboracao_ui <- function(altura = 30) {
  tags$span(class = "elab",
            if (file.exists(file.path("www", LOGO_SDS))) tags$img(src = LOGO_SDS, alt = "Sala de Situação de Saúde",
                                                                  style = sprintf("height:%dpx;width:auto;", altura)),
            tags$span("Elaboração: ", tags$b("Sala de Situação de Saúde"), " — Faculdade de Ciências da Saúde"))
}

## =============================================================================
## Estilo (fontes maiores; sem espacos sobrando)
## =============================================================================
css_painel <- "
  html { font-size:16px; }
  body { background:#F1F5F9; color:#1E293B; }

  /* Navbar limpa e clara no estilo Bento */
  .navbar { background:#FFFFFF !important; border-bottom:1px solid #E2E8F0; padding:8px 16px; box-shadow:0 1px 3px rgba(15,23,42,.04); }
  .navbar .nav-link, .navbar .navbar-brand { color:#334155 !important; font-size:.95rem; font-weight:600; }
  .navbar .nav-link.active { color:#003366 !important; border-bottom:3px solid #003366; font-weight:800; }
  .navbar .nav-link:hover { color:#003366 !important; }
  .nav-brand { display:flex; align-items:center; gap:10px; }
    .logo-caixa { display:inline-flex; align-items:center; height:52px; padding:0 4px; }   /* sem caixa: os logos têm fundo transparente */
  .logo-caixa img { height:46px; width:auto; }
  .brand-t { font-weight:800; font-size:1.08rem; color:#0F172A; line-height:1.1; }
  .brand-s { font-size:.76rem; color:#64748B; }
  .relogio { font-family:monospace; font-size:.82rem; color:#64748B; white-space:nowrap; }

  /* Seletor de concelho integrado ao topo */
  .nav-seletor .shiny-input-container { margin-bottom:0 !important; width:240px !important; }
  .nav-seletor .selectize-input { border-radius:10px !important; border:1px solid #CBD5E1 !important; background:#F8FAFC !important; font-weight:600; padding:6px 12px !important; min-height:36px !important; }

  /* Cartoes Bento */
  .card { border:1px solid #E2E8F0; border-radius:16px; box-shadow:0 2px 8px rgba(15,23,42,.04); margin-bottom:16px; background:#FFFFFF; overflow:hidden; }
  .card-header { background:#FFFFFF; font-weight:800; color:#0F172A; font-size:.98rem; border-bottom:1px solid #F1F5F9; padding:12px 16px; display:flex; justify-content:space-between; align-items:center; gap:8px; }
  .card-body { padding:16px; }
  .card-body .html-fill-item { flex:0 0 auto !important; }   /* itens do cartão não esticam para preencher a altura */
  /* Hero Card escuro (Linha 1 - Esquerda) */
  .bento-hero { background:linear-gradient(135deg, #0F172A 0%, #003366 100%); color:#FFFFFF; border-radius:16px; padding:22px 24px; height:100%; display:flex; flex-direction:column; justify-content:space-between; box-shadow:0 4px 14px rgba(0,51,102,.18); }
  .hero-top { display:flex; justify-content:space-between; align-items:flex-start; gap:12px; }
  .hero-temp { font-size:3.4rem; font-weight:800; line-height:1; letter-spacing:-.03em; }
  .hero-loc { font-size:1.25rem; font-weight:700; margin-bottom:6px; }
  .hero-sub { font-size:.86rem; color:#CBD5E1; }
  .hero-metrics { display:grid; grid-template-columns:repeat(4, minmax(0,1fr)); gap:10px; margin-top:18px; padding-top:14px; border-top:1px solid rgba(255,255,255,.15); }
    .hero-horas { display:grid; grid-template-columns:repeat(6, minmax(0,1fr)); gap:8px; text-align:center; margin-top:14px; }
  .hero-h { background:rgba(255,255,255,.07); border-radius:10px; padding:8px 4px; }
  .hero-m-lab { font-size:.72rem; text-transform:uppercase; letter-spacing:.05em; color:#94A3B8; }
  .hero-m-val { font-size:1.05rem; font-weight:700; color:#FFFFFF; }

  /* Badges */
  .badge-nivel { display:inline-block; border-radius:999px; padding:4px 12px; font-size:.82rem; font-weight:700; white-space:nowrap; }

  /* Faixa dos 6 Eventos */
  .tiles { display:grid; grid-template-columns:repeat(6, minmax(0,1fr)); gap:14px; margin-bottom:16px; }
  .tile { border:1px solid #E2E8F0; border-top:5px solid #8A938D; border-radius:14px; padding:14px 16px; background:#FFFFFF; box-shadow:0 2px 6px rgba(15,23,42,.03); transition:transform .12s ease; }
  .tile:hover { transform:translateY(-2px); }
  .tile-top { font-weight:800; color:#0F172A; font-size:.98rem; margin-bottom:8px; }
  .tile-val { font-size:.92rem; color:#334155; margin-top:10px; font-weight:600; }
  .tile-src { font-size:.76rem; color:#64748B; margin-top:6px; }
  .tile-man { font-size:.78rem; color:#c00000; font-weight:700; margin-top:4px; }

  /* Previsao 7 dias compacta (Linha 3 - Esquerda) */
  .fc-bento { display:grid; grid-template-columns:repeat(7, minmax(0,1fr)); gap:8px; }
  .fc-b-day { background:#F8FAFC; border:1px solid #E2E8F0; border-top:4px solid #8A938D; border-radius:12px; padding:10px 6px; text-align:center; font-size:.84rem; }
  .fc-b-day.hoje { background:#EFF6FF; border-color:#93C5FD; }
  .fc-b-date { font-weight:800; color:#0F172A; font-size:.82rem; margin-bottom:6px; }
  .fc-b-tmax { font-size:1.15rem; font-weight:800; color:#0F172A; line-height:1.1; }
  .fc-b-tmin { font-size:.82rem; color:#64748B; margin-bottom:6px; }
  .fc-b-meta { font-size:.76rem; color:#475569; line-height:1.4; }

  /* Matriz compacta (Linha 3 - Direita) */
  .rm-mini { border-collapse:separate; border-spacing:3px; width:100%; }
  .rm-mini td, .rm-mini th { text-align:center; border-radius:6px; font-size:.74rem; padding:4px 2px; }
  .rm-mini th { background:#F1F5F9; color:#334155; font-weight:700; }
  .rm-mini td.cel { height:38px; font-weight:800; font-size:.82rem; vertical-align:middle; }
  .rm-chip-mini { display:inline-block; background:rgba(255,255,255,.95); color:#0F172A; border-radius:6px; padding:0 4px; margin:1px; font-size:.66rem; font-weight:800; }

  /* Demais abas (mantidas do original) */
  .sb-titulo { font-size:.78rem; font-weight:800; color:#003366; letter-spacing:.05em; text-transform:uppercase; margin:12px 0 6px; }
  .leg { display:flex; align-items:center; gap:7px; font-size:.86rem; margin:4px 0; }
  .leg i { width:14px; height:14px; border-radius:3px; display:inline-block; }
  .fonte-st { font-size:.84rem; margin:4px 0; color:#35424A; }
  .unid-grid { display:grid; grid-template-columns:repeat(3, minmax(0,1fr)); gap:10px; }
  .unid { border-radius:10px; padding:10px 12px; }
  .unid .n { font-size:.95rem; font-weight:800; }
  .unid .s { font-size:.86rem; opacity:.95; }
  .q-tab { width:100%; font-size:.9rem; border-collapse:collapse; }
  .q-tab th { color:#003366; font-weight:700; border-bottom:2px solid #EEF1F4; padding:5px 6px; text-align:left; }
  .q-tab td { border-bottom:1px solid #EEF1F4; padding:6px; vertical-align:middle; }
  .rm-table { border-collapse:separate; border-spacing:4px; width:100%; }
  .rm-table td, .rm-table th { text-align:center; vertical-align:top; border-radius:6px; font-size:.82rem; padding:6px 4px; }
  .rm-table td.cel { height:74px; font-weight:800; font-size:1.05rem; }
  .rm-table td.cel small { display:block; font-size:.75rem; font-weight:600; }
  .rm-table th { background:#EEF1F4; color:#003366; font-weight:700; }
  .rm-chip { display:inline-block; background:rgba(255,255,255,.95); color:#1b2a35; border-radius:9px; padding:1px 7px; margin:3px 1px 0; font-size:.75rem; font-weight:700; }
  .fc-grid { display:grid; grid-template-columns:repeat(7, minmax(0,1fr)); gap:10px; }
  .fc-day { border:1px solid #E2E8F0; border-top:6px solid #8A938D; border-radius:12px; padding:10px; font-size:.9rem; line-height:1.6; background:#fff; }
  .fc-day.hoje { outline:2px solid #003366; }
  .fc-date { font-weight:800; color:#003366; font-size:.98rem; }
  .fc-t { font-size:1.3rem; font-weight:800; color:#003366; }
  .fc-t small { font-size:.92rem; color:#5B655F; }
  .det { font-size:.9rem; margin:0; padding-left:18px; }
  .regra { font-size:.84rem; color:#5B655F; background:#F8FAFC; border-radius:8px; padding:8px 10px; margin:8px 0; }
  .nota { font-size:.84rem; color:#64748B; margin-top:6px; line-height:1.5; }
  .explica { font-size:.86rem; color:#35424A; line-height:1.55; margin-top:10px; border-top:1px solid #EEF1F4; padding-top:10px; }
  .colapsa { margin-top:8px; }
  .colapsa > summary { font-weight:700; color:#003366; font-size:.9rem; cursor:pointer; }
  .rodape { text-align:center; font-size:.86rem; color:#64748B; padding:16px 10px; border-top:1px solid #E2E8F0; margin-top:16px; background:#fff; }
  .rodape b { color:#0F172A; }
  .elab { display:inline-flex; align-items:center; gap:10px; margin-bottom:4px; }

  /* Complementos: regras do estilo anterior ainda usadas nas outras abas */
  .explica p { margin-bottom:7px; }
  .explica .fontes { font-size:.8rem; color:#64748B; }
  .explica a { color:#1F6FA3; }
  .links-linha { font-size:.9rem; }
  .links-linha a { margin-right:14px; }
  .metod h5 { color:#003366; font-weight:800; margin-top:16px; }
  .metod { font-size:.95rem; }
  .metod .colapsa { border-bottom:1px solid #EEF1F4; margin:0 0 8px; padding-bottom:6px; }
  .metod .colapsa > summary { font-size:1.05rem; font-weight:800; }
  .table, .dataTable { font-size:.92rem; }
  .bol-prev { border:1px solid #E2E8F0; border-radius:8px; padding:18px; background:#fff; }
  details > summary { cursor:pointer; }
  .tile-src summary, .regra summary, .nota summary { font-weight:700; color:#003366; }
  summary.sb-titulo { cursor:pointer; }
  .nav-tabs .nav-link { font-weight:600; }

  @media (max-width: 1200px) {
    .tiles { grid-template-columns:repeat(3, 1fr); }
    .fc-bento, .fc-grid { grid-template-columns:repeat(4, 1fr); }
  }
  @media (max-width: 768px) {
    .tiles, .fc-bento, .fc-grid, .unid-grid { grid-template-columns:repeat(2, 1fr); }
    .hero-metrics { grid-template-columns:repeat(2, 1fr); }
  }
"

## Estilo do boletim (previa no painel e arquivo baixado) — modelo de boletim tecnico em paginas A4
css_boletim <- "
  .bol-prev { background:#E9EDF1 !important; overflow:auto; max-height:1300px; padding:16px !important; }
  .boletim { font-family:'Segoe UI', Arial, sans-serif; color:#1c2b3a; font-size:12.5px; line-height:1.5; }
  .boletim * { -webkit-print-color-adjust:exact; print-color-adjust:exact; box-sizing:border-box; }
  .boletim .pg { width:210mm; min-height:297mm; margin:0 auto 16px; padding:17mm 15mm 24mm; background:#fff;
                 position:relative; box-shadow:0 2px 12px rgba(0,0,0,.15); page-break-after:always; break-after:page; }
  .boletim .faixa { position:absolute; top:0; left:0; right:0; height:8px; display:flex; }
  .boletim .faixa i, .boletim .capa-barra i { flex:1; display:block; }
  .boletim .f1 { background:#006633; } .boletim .f2 { background:#ffffff; } .boletim .f3 { background:#003366; }
  .boletim .pg-cab { text-align:center; margin-bottom:12px; }
  .boletim .pg-cab .t { font-size:21px; font-weight:800; color:#1c2b3a; }
  .boletim .pg-cab .s { font-size:11.5px; color:#5B655F; }
  .boletim .pg-rod { position:absolute; left:15mm; right:15mm; bottom:8mm; display:flex; justify-content:space-between;
                     align-items:center; font-size:10.5px; color:#5B655F; border-top:1px solid #DDE2DB; padding-top:5px; }
  .boletim .pg-rod img { height:22px; margin-right:8px; }
  .boletim h2 { font-size:17px; font-weight:800; color:#1F4E79; margin:8px 0 8px; }
  .boletim h3 { font-size:14px; font-weight:800; color:#1F4E79; margin:12px 0 6px; }
  .boletim h4 { font-size:13px; font-weight:800; color:#1c2b3a; margin:8px 0 2px; }
  .boletim h5 { font-size:13.5px; font-weight:800; color:#1F4E79; margin:12px 0 4px; }
  .boletim .cols2 { column-count:2; column-gap:8mm; text-align:justify; }
  .boletim .cols2 p { margin:0 0 7px; }
  .boletim .fig { margin:10px 0 12px; break-inside:avoid; }
  .boletim .cap { font-size:11px; color:#1F4E79; font-style:italic; margin-top:4px; }
  .boletim .cap b { font-style:italic; }
  .boletim .leg-u { display:flex; flex-wrap:wrap; gap:4px 14px; font-size:11px; margin-top:3px; }
  .boletim .leg-u i { display:inline-block; width:18px; height:4px; border-radius:2px; vertical-align:middle; margin-right:5px; }
  .boletim table.tab { width:100%; border-collapse:collapse; font-size:11.5px; }
  .boletim table.tab th { background:#EEF1F4; color:#1F4E79; text-align:left; padding:5px 6px; border:1px solid #DDE2DB; }
  .boletim table.tab td { padding:5px 6px; border:1px solid #DDE2DB; vertical-align:top; }
  .boletim td.niv { font-weight:700; white-space:nowrap; text-align:center; }
  .boletim .b-det { font-size:10.5px; color:#5B655F; }
  .boletim .prog { background:#F6F8FA; border-left:5px solid #1F4E79; padding:10px 14px; margin:6px 0 12px; }
  .boletim .prog p { margin:0 0 4px; }
  .boletim .acoes { border:1px solid #DDE2DB; border-radius:6px; padding:8px 14px; }
  .boletim .acoes ul { columns:2; column-gap:8mm; margin:4px 0 0; padding-left:18px; }
  .boletim .b-obs { background:#F6F8FA; border-left:5px solid #006633; padding:8px 12px; white-space:pre-wrap; }
  .boletim .chip { display:inline-block; border-radius:10px; padding:1px 9px; font-weight:700; font-size:11px; margin:2px 4px 2px 0; }
  .boletim .exp td { padding:4px 8px 4px 0; vertical-align:top; border:none; }
  .boletim .exp td:first-child { font-weight:800; color:#1F4E79; white-space:nowrap; }
  .boletim .capa { padding:0; overflow:hidden; color:#fff;
                   background:linear-gradient(160deg, #002244 0%, #003366 45%, #0b4f7a 70%, #006633 100%); }
  .boletim .capa-circ { position:absolute; border-radius:50%; border:2px solid rgba(255,255,255,.10); }
  .boletim .capa-circ.c1 { width:520px; height:520px; right:-180px; top:-140px; }
  .boletim .capa-circ.c2 { width:380px; height:380px; right:-110px; top:-70px; border-color:rgba(255,210,31,.18); }
  .boletim .capa-circ.c3 { width:640px; height:640px; left:-300px; bottom:-320px; }
  .boletim .capa-in { position:relative; padding:24mm 18mm; min-height:297mm; display:flex; flex-direction:column; }
  .boletim .capa-logos img { height:46px; background:#fff; border-radius:6px; padding:4px 8px; margin-right:8px; }
  .boletim .capa-tag { margin-top:34mm; font-size:13px; letter-spacing:.25em; text-transform:uppercase; color:#ffd21f; font-weight:700; }
  .boletim .capa-tit { font-size:50px; line-height:1.02; font-weight:900; text-transform:uppercase; margin-top:6px; letter-spacing:.01em; }
  .boletim .capa-sub { font-size:15px; margin-top:10px; color:#DCE6F0; }
  .boletim .capa-box { margin-top:26mm; border:2px solid #fff; padding:10px 16px; font-size:16px; font-weight:600; }
  .boletim .capa-barra { display:flex; height:9px; }
  .boletim .capa-barra .f2 { background:#fff; }
  .boletim .capa-barra .f3 { background:#1F6FA3; }
  .boletim .capa-num { text-align:center; margin-top:8mm; font-size:14px; color:#DCE6F0; }
  .boletim .capa-rod { margin-top:auto; font-size:12px; color:#C9D6E5; border-top:1px solid rgba(255,255,255,.25); padding-top:8px; }
  @media print {
    @page { size:A4; margin:0; }
    body { margin:0 !important; background:#fff !important; }
    .boletim .pg { margin:0; box-shadow:none; min-height:296.5mm; }
  }
"

## Estilo extra: visao nacional (painel de TV), sargaco, vulnerabilidade, clima e saude
css_tv <- "
  /* ===== Visao nacional: tela 16:9 da TV da Sala (fundo branco + selos vazados) ===== */
  .tv-wrap { display:flex; flex-direction:column; gap:8px; height:calc(100vh - 92px); min-height:620px;
             background:#FFFFFF; color:#0F172A; padding:6px 8px; border-radius:12px; }
  .tv-barra { display:flex; justify-content:space-between; align-items:center; gap:12px; background:#FFFFFF;
              border:1px solid #E2E8F0; border-left:6px solid #003366; border-radius:12px; padding:6px 14px; }
  .tv-barra-esq { display:flex; align-items:center; gap:14px; min-width:0; }
  .tv-logos { display:none; align-items:center; gap:8px; }
  .tv-logos .logo-caixa { height:44px; }
  .tv-logos .logo-caixa img { height:40px; width:auto; }
  .tv-t { font-weight:800; color:#003366; font-size:clamp(15px, 1.15vw, 28px); line-height:1.15; }
  .tv-h { color:#64748B; font-size:clamp(11px, .75vw, 17px); }
  .tv-barra-dir { display:flex; align-items:center; gap:12px; flex-shrink:0; }
  .tv-relogio { display:none; font-family:monospace; font-weight:800; color:#003366; background:#FFFFFF; border:1px solid #BFDBFE;
                border-radius:8px; padding:3px 10px; font-size:clamp(13px, 1vw, 24px); }
  .btn-tv { border:1px solid #003366; color:#003366; background:#fff; border-radius:8px; padding:4px 12px; font-weight:700;
            font-size:clamp(11px, .78vw, 16px); cursor:pointer; }
  .btn-tv:hover { background:#003366; color:#fff; }

  /* Faixa superior: os 4 cards de nivel continuam pintados */
  .tv-topo { display:grid; grid-template-columns:repeat(4, minmax(0,1fr)) minmax(0,1.4fr) minmax(0,2fr); gap:8px; }
  .tv-kpi { border-radius:10px; padding:6px 12px; background:#FFFFFF; border:1px solid #E2E8F0; display:flex; flex-direction:column;
            justify-content:center; line-height:1.15; min-height:0; }
  .tv-kpi .k-n { font-size:clamp(22px, 2.1vw, 50px); font-weight:800; line-height:1; }
  .tv-kpi .k-l { font-size:clamp(10px, .72vw, 16px); font-weight:700; margin-top:3px; }
  .tv-kpi .k-s { font-size:clamp(10px, .7vw, 15px); color:#334155; margin-top:3px; }
  .tv-ev-pill { display:inline-flex; align-items:center; gap:4px; background:#FFFFFF; border:1px solid #CBD5E1; border-radius:8px;
                padding:1px 8px; margin:2px 4px 2px 0; font-weight:700; color:#1E293B; }
  .tv-ev-pill.ativo { background:#FFFFFF; border-color:#D97706; color:#B45309; }

  /* Ordem das colunas: Ilhas (esq) | Mapa (centro) | Alertas prioritarios (dir) */
  .tv-corpo { flex:1 1 auto; min-height:0; display:grid; grid-template-columns:45% 32% 23%; gap:10px; }
  .tv-painel { min-height:0; height:100%; background:#FFFFFF; border:1px solid #CBD5E1; border-radius:12px; display:flex;
               flex-direction:column; overflow:hidden; }
  .tv-painel-h { flex:0 0 auto; font-size:clamp(11px, .75vw, 16px); font-weight:800; text-transform:uppercase; letter-spacing:.04em;
                 color:#003366; background:#FFFFFF; padding:7px 12px; border-bottom:1px solid #E2E8F0;
                 display:flex; justify-content:space-between; align-items:center; }
  .tv-painel-h small { font-weight:600; color:#64748B; text-transform:none; letter-spacing:0; }
  .tv-mapa { flex:1 1 auto; min-height:0; position:relative; }
  .tv-mapa > div { position:absolute; top:0; bottom:0; left:0; right:0; height:auto !important; }

  /* Ilhas em 3 colunas: tudo em fundo branco com bordas nitidas */
  .tv-ilhas-grid { flex:1 1 auto; min-height:0; padding:8px; background:#FFFFFF;
                   display:grid; grid-template-columns:repeat(3, minmax(0,1fr)); gap:8px; }
   .tv-col { display:flex; flex-direction:column; gap:12px; min-height:0; }
    /* Cada ilha = um bloco: contorno escuro + faixa azul-marinho a esquerda */
  .tv-ilha { display:flex; flex-direction:column; background:#FFFFFF; border:1.5px solid #94A3B8;
             border-left:5px solid #003366; border-radius:10px; overflow:hidden; min-height:0;
             box-shadow:0 1px 3px rgba(15,23,42,.10); }
  /* Cabecalho da ilha: fundo azul bem claro e linha azul embaixo */
  .tv-ilha-t { flex:0 0 auto; display:flex; justify-content:space-between; align-items:center;
               font-weight:800; color:#003366; background:#EAF1F8; border-bottom:2px solid #003366;
               font-size:clamp(11px, .78vw, 17px); padding:4px 8px; text-transform:uppercase; letter-spacing:.03em; }
  .tv-ilha-qtd { font-size:.76em; font-weight:600; color:#64748B; }
  .tv-ilha-body { flex:1 1 auto; display:flex; flex-direction:column; padding:2px 6px; min-height:0; }

  /* Linha do concelho: Nome -> Vulnerabilidade (vazada) -> Icones -> Circulo do nivel (vazado) */
   .tv-row { flex:1 1 0; display:flex; align-items:center; gap:5px; padding:1px 4px; border-radius:0;
            cursor:pointer; min-height:0; border-bottom:1px solid #E2E8F0;
            font-size:clamp(10.5px, .74vw, 17px); }
  .tv-row:nth-child(even) { background:#F8FAFC; }   /* zebra: alterna branco e cinza claro */
  .tv-row:last-child { border-bottom:none; }
  .tv-row:hover { background:#E0ECF8; }
  .tv-nome { flex:1 1 auto; white-space:nowrap; overflow:hidden; text-overflow:ellipsis; font-weight:600; color:#0F172A; }
  .tv-vuln { flex:0 0 auto; background:#FFFFFF; border:1.5px solid #94A3B8; border-radius:999px;
             padding:0 6px; font-size:.72em; font-weight:700; white-space:nowrap; line-height:1.45; }
  .tv-ic { flex:0 0 auto; white-space:nowrap; font-size:.9em; }
  .tv-num { flex:0 0 auto; width:1.65em; height:1.65em; display:inline-flex; align-items:center; justify-content:center;
            background:#FFFFFF; border:2px solid #8A938D; border-radius:50%; font-weight:800; line-height:1; }
  .tv-mini-out { display:inline-block; background:#FFFFFF; border:1.5px solid #8A938D; border-radius:999px;
                 padding:0 8px; font-weight:800; font-size:.82em; white-space:nowrap; }

  /* Alertas prioritarios: cards brancos com faixa lateral e selos vazados */
  .tv-prio-lista { flex:1 1 auto; min-height:0; padding:8px; background:#FFFFFF; display:flex; flex-direction:column; gap:7px; overflow:hidden; }
  .tv-prio-card { flex:1 1 0; min-height:0; background:#FFFFFF; border:1px solid #E2E8F0; border-left:5px solid #8A938D; border-radius:8px;
                  padding:5px 10px; cursor:pointer; display:flex; flex-direction:column; justify-content:center; overflow:hidden; }
  .tv-prio-card:hover { background:#F8FAFC; }
  .tv-prio-top { display:flex; justify-content:space-between; align-items:center; gap:6px; }
  .tv-prio-nome { font-weight:800; color:#0F172A; font-size:clamp(12px, .88vw, 19px); white-space:nowrap; overflow:hidden; text-overflow:ellipsis; }
  .tv-prio-ev { font-size:clamp(10.5px, .72vw, 15px); color:#334155; font-weight:600; margin-top:2px; }
  .tv-prio-meta { display:flex; flex-wrap:wrap; gap:6px; align-items:center; margin-top:4px; font-size:clamp(10px, .68vw, 14px); color:#475569; }
  .tv-prio-mais { flex:0 0 auto; text-align:center; font-size:clamp(10px, .7vw, 15px); color:#475569; font-weight:700; }
  .tv-ok-box { flex:1; display:flex; flex-direction:column; justify-content:center; align-items:center; text-align:center;
               color:#166534; background:#FFFFFF; border:1.5px solid #2E7D32; border-radius:10px; }

  .tv-rodape { display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px; background:#FFFFFF;
               border:1px solid #E2E8F0; border-radius:10px; padding:4px 14px; font-size:clamp(10.5px, .72vw, 16px); color:#334155; }

  .tv-tab { width:100%; border-collapse:separate; border-spacing:3px; font-size:.86rem; }
  .tv-tab th { background:#EEF1F4; color:#003366; font-weight:800; padding:6px; text-align:center; border-radius:6px; }
  .tv-tab td { padding:5px 6px; border-radius:6px; text-align:center; }
  .tv-tab td.nome { text-align:left; font-weight:700; background:#F8FAFC; }
  .tv-tab tr.linha { cursor:pointer; }
  .tv-tab tr.linha:hover td.nome { background:#DBEAFE; }
  .tv-tab tr.ilha td { background:#003366; color:#fff; font-weight:800; text-align:left; }

  /* Modo TV: fundo totalmente branco, sem menu, mantendo logos e relogio */
  body.modo-tv { background:#FFFFFF !important; }
  body.modo-tv .navbar, body.modo-tv .rodape, body.modo-tv .tv-extra { display:none !important; }
  body.modo-tv .container-fluid, body.modo-tv main { padding:6px 10px !important; background:#FFFFFF !important; }
   body.modo-tv .tv-wrap { height:calc(100vh - 12px); padding:0; }
  body.modo-tv .tab-pane { margin-top:0 !important; }   /* tira os 20px de cima: o rodape cabe na tela */
  /* Mapas que preenchem o card inteiro (sem faixa vazia embaixo) */
  .mapa-cheio .card-body { display:flex; flex-direction:column; }
  .mapa-cheio .card-body > .html-widget { flex:1 1 auto; height:auto !important; min-height:560px; }
  body.modo-tv .tv-logos { display:flex; }
  body.modo-tv .tv-relogio { display:inline-block; }

  /* Graficos e mapas de calor (Vulnerabilidade e Clima e Saude) */
  .hm-tab { border-collapse:separate; border-spacing:2px; font-size:.8rem; width:100%; }
  .hm-tab th { background:#EEF1F4; color:#003366; font-weight:700; padding:4px; text-align:center; vertical-align:bottom; font-size:.74rem; }
  .hm-tab td { padding:3px 5px; text-align:center; border-radius:4px; white-space:nowrap; }
  .hm-tab td.nome { text-align:left; font-weight:700; background:#F8FAFC; }
  .hm-leg { display:flex; align-items:center; gap:6px; font-size:.78rem; color:#475569; margin:6px 0; flex-wrap:wrap; }
  .hm-leg i { display:inline-block; width:26px; height:12px; border-radius:3px; }

  .sarg-ponto { font-size:.9rem; background:#F8FAFC; border-radius:8px; padding:8px 10px; margin-top:8px; }
  .vuln-chip { display:inline-block; border-radius:999px; padding:2px 10px; font-size:.78rem; font-weight:700; }
  .cs-card { border:1px solid #E2E8F0; border-left:6px solid #003366; border-radius:12px; padding:12px 14px; margin-bottom:12px; background:#fff; }
  .cs-card h5 { font-weight:800; color:#0F172A; margin:0 0 6px; font-size:1rem; }
  .cs-card .cs-l { font-size:.88rem; margin:3px 0; }
   .cs-card .cs-f { font-size:.76rem; color:#64748B; margin-top:6px; }
  /* Eventos da aba Saude em 2 colunas sem buracos (cada card ocupa so a altura do seu texto) */
  .cs-grid { column-count:2; column-gap:14px; }
  .cs-grid .cs-card { break-inside:avoid; display:inline-block; width:100%; }
  @media (max-width: 900px) { .cs-grid { column-count:1; } }
  /* Menu de cima numa linha so em tela de notebook (~1336 px) */
  .navbar .nav-link { font-size:.82rem !important; padding:6px 6px !important; white-space:nowrap; }
  .navbar .navbar-nav .nav-item { margin:0 !important; }
  .navbar .navbar-nav { gap:4px !important; }
  .brand-t { font-size:.84rem; line-height:1.15; }
  .brand-s { display:none; }
  .nav-brand { gap:6px; }
  .nav-brand .logo-caixa { height:36px; padding:0 2px; }
  .nav-brand .logo-caixa img { height:30px; }
  .navbar-brand { margin-right:8px !important; }
  /* Concelho e relogio no canto direito do menu, um embaixo do outro */
  .nav-direita { display:flex; flex-direction:column; align-items:flex-end; gap:2px; }
  .nav-direita .shiny-input-container, .nav-direita .form-group { width:150px !important; margin:0 !important; }
  .nav-direita .selectize-input { padding:4px 10px !important; min-height:0 !important; font-size:.85rem; }
  .nav-direita .relogio { font-size:.72rem; }
  /* O seletor some (o relogio fica) nas abas que mostram todos os concelhos */
   body[data-aba='nacional'] .nav-direita .shiny-input-container, body[data-aba='sargaco'] .nav-direita .shiny-input-container,
  body[data-aba='vulnerabilidade'] .nav-direita .shiny-input-container, body[data-aba='clima_saude'] .nav-direita .shiny-input-container { visibility:hidden; }
  /* Legenda das categorias de risco numa linha so */
  .leg-linha { display:flex; flex-wrap:wrap; gap:6px 16px; }
  @media (max-width: 1100px) {
    .tv-wrap { height:auto; }
    .tv-topo { grid-template-columns:repeat(3, minmax(0,1fr)); }
    .tv-corpo { grid-template-columns:1fr; }
    .tv-painel { height:auto; }
    .tv-mapa { height:420px; }
  }
"

## Botao do modo TV: tela cheia + esconde menu. Sai com Esc ou clicando de novo.
js_tv <- "
function alternarModoTV(){
  var b=document.body; b.classList.toggle('modo-tv');
  if (b.classList.contains('modo-tv')) { if (document.documentElement.requestFullscreen) document.documentElement.requestFullscreen().catch(function(){}); }
  else if (document.fullscreenElement && document.exitFullscreen) { document.exitFullscreen(); }
  setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 400);
}
$(document).on('shiny:value', function(e){
  if (e.name === 'mapa_nacional' || e.name === 'mini_mapa') setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 300);
});
document.addEventListener('fullscreenchange', function(){
  if (!document.fullscreenElement) document.body.classList.remove('modo-tv');
  setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 400);
});
// Abre direto no modo TV (sem menu). A tela cheia o navegador so libera com clique: na TV, apertar F11.
document.addEventListener('DOMContentLoaded', function(){
  document.body.classList.add('modo-tv');
  document.body.dataset.aba = 'nacional';   // aba aberta (usada para esconder o seletor de concelho)
  setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 400);
});
// Ao sair da Visao nacional (ex.: clicou num concelho), o menu volta a aparecer
$(document).on('shown.bs.tab', function(e){
  if (!$(e.target).closest('.navbar').length) return;   // so as abas do menu de cima
  var aba = $(e.target).attr('data-value');
  document.body.dataset.aba = aba;
  if (aba !== 'nacional') document.body.classList.remove('modo-tv');
});
"

legenda_niveis <- tagList(lapply(LEVELS, function(l)
  div(class = "leg", tags$i(style = sprintf("background:%s;", LEVEL_COLOR[[l]])),
      tags$b(LEVEL_LABEL[[l]]), tags$span(class = "nota", style = "margin:0 0 0 4px;", LEVEL_DESC[[l]])))
)
legenda_risco <- tagList(lapply(names(RISCO_COR), function(ct)
  div(class = "leg", tags$i(style = sprintf("background:%s;", RISCO_COR[[ct]])), ct))
)

## Auxiliares de interface: blocos recolhiveis (HTML nativo, sem dependencia extra)
colapsavel <- function(conteudo, titulo = "Como ler, critérios e fontes") {
  tags$details(class = "colapsa", tags$summary(titulo), conteudo)
}
secao <- function(titulo, ..., aberta = FALSE) {
  tags$details(class = "colapsa", open = if (aberta) NA else NULL, tags$summary(titulo), ...)
}

axis_card_ui <- function(axis) {
  aid <- axis$id
  card(
    card_header(tags$span(axis$icone, " ", axis$evento), uiOutput(paste0("badge_", aid), inline = TRUE)),
    uiOutput(paste0("auto_box_", aid)),
    tags$details(class = "regra", tags$summary("Regra de classificação"), axis$regra),
    selectInput(paste0("modo_", aid), "Controle institucional",
                choices = c("Automático — seguir as fontes" = "automatico",
                            setNames(LEVELS, paste0("Sobrepor manualmente: ", unname(LEVEL_LABEL[LEVELS])))),
                selected = "automatico", width = "100%"),
    uiOutput(paste0("updated_", aid)),
    tags$details(class = "nota", tags$summary("Fontes"), axis$fontes)
  )
}

metodologia_ui <- div(
  class = "metod",
  secao("Níveis operacionais (0 a 3)", aberta = TRUE,
  p("Cada evento recebe um nível de 0 a 3, calculado a partir dos dados climáticos com limiares provisórios. ",
    "O nível do concelho é o maior entre os eventos. O painel sugere o nível; a decisão operacional é da Sala de Situação, ",
    "que pode definir o nível manualmente em cada evento (aba Indicadores)."),
  tags$table(class = "table table-sm",
    tags$thead(tags$tr(tags$th("Nível"), tags$th("Como o painel usa"))),
    tags$tbody(lapply(LEVELS, function(l) tags$tr(tags$td(badge_nivel(l)), tags$td(LEVEL_DESC[[l]]))))),
  p(class = "nota", "A correspondência entre os limiares de cada evento e os níveis é provisória, a validar com o INMG e o INSP. ",
    "Quando há mais de uma fonte, vale a de maior gravidade. Ausência de dado aparece como “sem leitura” e não equivale ao nível 0.")
  ),
  secao("Matriz de risco (4 × 4)",
  p("A possibilidade (P, de 1 a 4) vem do nível de cada evento (nível 0 = 1 … nível 3 = 4); o impacto (I, de 1 a 4) é um valor de referência por evento. ",
    "Nível de Risco NR = P × I (1 a 16). Categorias provisórias, proporcionais ao máximo como na matriz anterior da equipe: Baixo 1–4, Moderado 6–8, Alto 9–12, Muito alto 16. ",
    "O NPR é o maior NR entre os eventos com leitura válida. Baixa umidade e sargaço são só informativos e não entram no risco. ",
    "A ideia de cruzar impacto e probabilidade em quatro cores segue as diretrizes da OMM para avisos baseados em impacto (WMO-No. 1150, 2015).")
  ),
  secao("Fonte única da climatologia: ERA5",
  p("Os percentis locais (P90/P95 de Tmáx e Tmín, P10 da UR mínima), a normal mensal, o T95 e o EHF85 vêm todos da reanálise ERA5 (ECMWF, 0,25°), 1991–2020, ",
    "com janela de 5 dias centrada em cada data, como nos índices do ETCCDI. O padrão do Open-Meteo mistura produtos (ERA5-Land, ERA5 e IFS) ao longo do tempo, ",
    "o que cria saltos artificiais na série; o ERA5-Land não tem dado para Sal e Brava. Por isso o painel usa só ERA5, a mesma reanálise do cliMAPAS-CV (INGT, 2025). ",
    "A previsão é comparada ao P90 do ERA5 corrigido pelo viés médio entre a previsão e o ERA5 nos dias recentes, no mesmo ponto.")
  ),
  secao("O que é calculado por concelho e o que é regional",
  tags$table(class = "table table-sm",
             tags$thead(tags$tr(tags$th("Evento"), tags$th("Componente"), tags$th("Escala"))),
             tags$tbody(
               tags$tr(tags$td("Calor extremo"), tags$td("Onda de calor (Tmáx e Tmín × P90/P95 locais); EHF e UTCI só informativos"), tags$td("Por concelho (coordenada da sede; grade do modelo de ~10–25 km)")),
               tags$tr(tags$td("Baixa umidade"), tags$td("UR mínima × P10 local (só informativo)"), tags$td("Por concelho")),
               tags$tr(tags$td("Focos de calor"), tags$td("Distância dos focos NASA FIRMS"), tags$td("Por concelho (distância real a cada foco)")),
               tags$tr(tags$td("Qualidade do ar"), tags$td("MP10 e MP2,5 (média de 24 h do CAMS)"), tags$td("CAMS: grade de ~40 km, igual para concelhos vizinhos; sem estação de superfície integrada")),
               tags$tr(tags$td("Tempestade"), tags$td("Chuva e vento"), tags$td("Por concelho")),
               tags$tr(tags$td("Sargaço"), tags$td("Registro de encalhes (Sala) e índice de algas por satélite (Copernicus Marine)"), tags$td("Registro por concelho; satélite em grade de ~1 km, média semanal")),
               tags$tr(tags$td("Avisos oficiais"), tags$td("INMG"), tags$td("Ainda não integrado (sem API pública)"))
             )),
  p(class = "nota", "As coordenadas são as sedes de concelho (aproximadas). Concelhos vizinhos de Santiago podem ter valores de modelo muito parecidos, ",
    "e o relevo das ilhas montanhosas (Santo Antão, Fogo) não é bem representado pela grade dos modelos.")
  ),
  secao("Fontes",
  tags$ul(
    tags$li("Avisos meteorológicos: INMG — ainda não integrados ao painel; consultar os avisos oficiais diretamente."),
    tags$li("Previsão, UTCI, EHF e índice de calor: Open-Meteo (modelos numéricos). Climatologia: ERA5 1991–2020 (Hersbach et al., 2020)."),
    tags$li("Onda de calor: índice WSDI (≥ 3 dias com Tmáx > P90 local), adotado para Cabo Verde no cliMAPAS-CV (INGT, 2025). Peso do calor noturno: estudo multicêntrico MCC sobre noites quentes (Environ Int, 2025)."),
    tags$li("Focos de calor: NASA FIRMS — satélites VIIRS (S-NPP, NOAA-20 e NOAA-21), últimas 24 h."),
    tags$li("Qualidade do ar: CAMS/Copernicus (modelo de composição atmosférica), via Open-Meteo; limiares pelas Diretrizes de Qualidade do Ar da OMS (2021). Medições de referência para validar o modelo: Observatório Atmosférico de Cabo Verde (CVAO, São Vicente) e fotômetro AERONET (Sal)."),
    tags$li("Sargaço: Copernicus Marine Service, produto MULTIOBS_GLO_BGC_SURFACE_NRT_015_016 (CLS; DOI 10.48670/mds-00363), e registro de encalhes da Sala."),
    tags$li("Vulnerabilidade: método do cliMAPAS-CV (INGT, 2025) com dados do Censo 2021 do INE por concelho (Quadros por Concelho; Parque habitacional e condições de vida)."),
    tags$li("Clima e saúde: Ministério da Saúde, Relatório Estatístico 2022 (notificações por Delegacia de Saúde, óbitos por concelho e causa, efetivos de saúde); PNASMC 2023–2027; Banco Mundial, CCDR Cabo Verde (2025).")
  )
  ),
  secao("Limitações",
  tags$ul(
    tags$li("Limiares, cortes entre níveis e impacto de referência provisórios, a validar com o INMG e as autoridades de saúde de Cabo Verde."),
    tags$li("Baixa umidade é só informativa: não há limiar validado para Cabo Verde. O P10 local indica o que é raro para o concelho, não o que causa dano à saúde."),
    tags$li("O índice de calor (NWS) usa categorias definidas nos Estados Unidos e não foi validado para Cabo Verde; é só informativo."),
    tags$li("O CAMS é um modelo de grade grossa (~40 km): não representa a poluição local nem a diferença entre concelhos vizinhos, e ainda não foi validado com medições de superfície em Cabo Verde. Em Praia (2011), o MP10 médio foi de 48 ± 64 µg/m³ (Pio et al., 2014), próximo da diretriz da OMS (45 µg/m³)."),
    tags$li("Previsões de chuva intensa em modelo global subestimam tempestades convectivas locais."),
    tags$li("A reanálise ERA5 tende a subestimar a Tmáx em células costeiras e a amplitude diária. Por isso o painel classifica por percentil local e corrige o P90 pelo viés previsão × ERA5; os valores absolutos de Tmáx exibidos são do modelo e podem ficar abaixo do medido nas estações do INMG (normais 1991–2020 no Boletim Climatológico 2024). A comparação estação a estação será refeita com a série ERA5."),
    tags$li("Sargaço por satélite: média semanal com cerca de uma semana de atraso; nuvens, reflexo do sol e poeira impedem a detecção; a grade de ~1 km não resolve a faixa junto à costa. Ausência de detecção não garante ausência de sargaço."),
    tags$li(paste0("Critérios operacionais: UTCI (só informativo) calculado com o valor mantido por pelo menos ", UTCI_HORAS_MIN,
                   " h no dia; tempestade classificada só pela chuva diária (≥ 20 e ≥ 50 mm; ETCCDI e CCKP); vento só como informação.")),
    tags$li("O NPR é calculado sobre 4 eventos (calor extremo, focos de calor, qualidade do ar e tempestade).")
  )
  )
)

## Memoria compartilhada do ultimo nivel automatico (evita log duplicado com 2+ usuarios)
LAST_AUTO <- new.env()

## Textos explicativos dos graficos (com fontes oficiais)
fonte_link <- function(txt, url) tags$a(href = url, target = "_blank", txt)

explica_7d <- div(class = "explica",
                  tags$p(tags$b("Como ler. "), "Cada cartão resume um dia na coordenada do concelho: temperatura máxima e mínima, ",
                         "umidade relativa mínima, UTCI de pico, chuva acumulada e probabilidade, vento e MP2,5 previsto. ",
                         "A cor do topo indica o pior nível previsto entre tempestade e Tmáx acima do P90 local (percentil 90 do concelho para a época, ERA5 1991–2020). A umidade e o UTCI aparecem só como informação. ",
                         "É um indicativo diário: a classificação de cada evento também considera dias consecutivos."),
                  tags$p(class = "fontes", tags$b("Fontes: "),
                         fonte_link("Open-Meteo — previsão por modelos numéricos", "https://open-meteo.com/en/docs"), " · ",
                         fonte_link("CAMS/Copernicus — previsão de qualidade do ar", "https://atmosphere.copernicus.eu/"), " · ",
                         "Limiares provisórios do painel."))

explica_72h <- div(class = "explica",
                   tags$p(tags$b("O que o gráfico mostra. "), "Previsão hora a hora para as próximas 72 horas na coordenada do concelho. ",
                          "No painel superior, a linha contínua é a temperatura do ar a 2 m; a tracejada é a sensação térmica ",
                          "(temperatura aparente), que combina temperatura, umidade, vento e radiação solar. ",
                          "No painel inferior, a linha azul é a umidade relativa do ar."),
                   tags$p(tags$b("Como ler. "), "A linha laranja tracejada é o P10 local da umidade relativa mínima para a época ",
                          "(ERA5, 1991–2020): valores abaixo dela são raros para o concelho nesta época do ano. ",
                          "É só referência: não há limiar de baixa umidade validado para Cabo Verde, e a umidade não define nível no painel. ",
                          "Os menores valores costumam ocorrer à tarde, quando a temperatura atinge o pico."),
                   tags$p(class = "fontes", tags$b("Fontes: "),
                          fonte_link("Open-Meteo — Forecast API", "https://open-meteo.com/en/docs"), " · ",
                          fonte_link("Hersbach et al. (2020) — reanálise ERA5", "https://doi.org/10.1002/qj.3803")))

explica_calor <- div(class = "explica",
                     tags$p(tags$b("Tmáx × P90 local. "), "Temperatura máxima diária (últimos 10 dias e previsão) comparada ao percentil 90 ",
                            "das máximas do concelho para a mesma época do ano (ERA5, 1991–2020, janela de 5 dias), já corrigido pelo viés previsão × ERA5. ",
                            "Onda de calor: 3 ou mais dias seguidos com Tmáx acima do P90 local (índice WSDI, adotado para Cabo Verde no cliMAPAS-CV, INGT, 2025). ",
                            "Critério provisório: Tmáx > P90 por 2 dias, ou onda prevista ou em curso = nível 1; Tmáx > P95 e Tmín > P90 por 3 dias = nível 2; ",
                            "essa condição por 5 dias = nível 3. A noite quente (Tmín acima do P90) é exigida a partir do nível 2 porque o calor noturno impede a ",
                            "recuperação do organismo e está associado a aumento da mortalidade (estudo multicêntrico MCC, 178 localidades em 44 países; Environ Int, 2025)."),
                     tags$p(tags$b("UTCI. "), "O Índice Climático Térmico Universal expressa, em °C, o estresse térmico que o ambiente externo ",
                            "impõe ao corpo humano, considerando temperatura, umidade, vento e radiação solar. Escala internacional: ",
                            "26–32 °C estresse moderado; 32–38 °C forte; 38–46 °C muito forte; acima de 46 °C extremo. ",
                            "A linha tracejada é o pico de uma hora; a contínua é o valor mantido por pelo menos ", UTCI_HORAS_MIN,
                            " h no dia. Estimado ao sol, com radiação solar prevista. No painel o UTCI é só informativo: a escala ",
                            "internacional não considera a aclimatação da população e não há limiares validados para Cabo Verde."),
                     tags$p(tags$b("EHF. "), "O Fator de Excesso de Calor combina quanto a média dos últimos 3 dias superou o percentil 95 ",
                            "da temperatura média histórica e quanto superou a média dos 30 dias anteriores (falta de aclimatação). ",
                            "EHF positivo indica condição de onda de calor; acima do EHF85 (percentil 85 dos EHF positivos de 1991–2020) a onda ",
                            "é severa; a partir de 3 × EHF85, extrema. Barras laranja = EHF positivo. No painel o EHF é só informativo: o índice foi ",
                            "criado e validado com dados de saúde na Austrália e não há validação para Cabo Verde."),
                     tags$p(tags$b("Índice de calor. "), "Índice do Serviço Meteorológico dos Estados Unidos (NWS) que combina temperatura e umidade ",
                            "(regressão de Rothfusz, 1990, sobre Steadman, 1979). A regressão completa só é usada quando a temperatura passa de cerca de 27 °C. ",
                            "Categorias do NWS: 27–32 °C cautela; 32–39 °C cautela extrema; 39–52 °C perigo; acima de 52 °C perigo extremo. ",
                            "No painel é só informativo: não considera sol nem vento e não foi validado para Cabo Verde."),
                     tags$p(class = "fontes", tags$b("Fontes: "),
                            "Rothfusz (1990), NWS Technical Attachment SR/SSD 90-23 · Steadman (1979), J Appl Meteorol 18:861–873 · ",
                            fonte_link("Bröde et al. (2012), Int J Biometeorol — UTCI", "https://doi.org/10.1007/s00484-011-0454-1"), " · ",
                            fonte_link("Nairn & Fawcett (2015), IJERPH — EHF", "https://doi.org/10.3390/ijerph120100227"), " · ",
                            fonte_link("Hersbach et al. (2020) — reanálise ERA5", "https://doi.org/10.1002/qj.3803"), " · ",
                            fonte_link("Estudo MCC sobre noites quentes (Environ Int, 2025)", "https://doi.org/10.1016/j.envint.2025.109719")))

sarg_explica_ui <- div(class = "explica",
  tags$p(tags$b("O que o mapa mostra. "), "Índice normalizado de algas flutuantes (NFAI), média semanal de satélites (Sentinel-3 OLCI e MODIS) ",
         "em grade de ~1 km, do serviço Copernicus Marine. Pixels coloridos indicam algas flutuantes detectadas; mar sem cor indica ausência de detecção ",
         "ou falta de observação (nuvem). Clique no mar para saber qual dos dois casos vale naquele ponto. Use a data para ver semanas anteriores."),
  tags$p(tags$b("Limitações. "), "Composição semanal com cerca de uma semana de atraso; nuvens, reflexo do sol e poeira (bruma seca) impedem a detecção; ",
         "a grade de ~1 km não resolve a faixa junto à costa, onde ocorre o encalhe. Ausência de detecção não garante ausência de sargaço. ",
         "Por isso o encalhe é acompanhado pelo registro da Sala. Não há limiar de risco validado: o evento é só informativo."),
  tags$p(tags$b("Contexto. "), "Cabo Verde registra encalhes de sargaço desde 2022, e 2025 foi o pior ano até agora (artigo na revista Phycology). ",
         "Os boletins mensais da Universidade do Sul da Flórida acompanham o Atlântico Leste, mas não servem para prever uma praia específica."),
  tags$p(class = "fontes", tags$b("Fontes: "),
         fonte_link("Copernicus Marine — Floating Sargassum algae detection Index (DOI 10.48670/mds-00363)", "https://doi.org/10.48670/mds-00363"), " · ",
         fonte_link("Pelagic Sargassum Inundation in the Central Atlantic Cabo Verde Archipelago (Phycology)", "https://eprints.whiterose.ac.uk/id/eprint/243551/"), " · ",
         fonte_link("USF — Sargassum Watch System (boletins)", "https://optics.marine.usf.edu/projects/SaWS.html"), " · ",
         fonte_link("EPA — Sargassum e saúde", "https://www.epa.gov/habs/sargassum-inundation-events-sies-impacts-human-health"), " · ",
         fonte_link("ANSES — exposição ao H₂S do sargaço", "https://www.anses.fr/en/node/121946")))

sarg_saude_ui <- div(
  p(class = "nota", style = "margin-top:0;", CLIMA_SAUDE$sargaco$efeitos),
  tags$ul(class = "det", lapply(ORIENTACOES_SARGACO, tags$li)),
  p(class = "nota", tags$b("Grupos mais sensíveis: "), CLIMA_SAUDE$sargaco$grupos))

vuln_explica_ui <- div(class = "explica", style = "border-top:none;margin-top:0;padding-top:0;",
  tags$p(tags$b("Método. "), "Mesmo método do cliMAPAS-CV (INGT, 2025, secção 5.1.3): variáveis do Censo em três dimensões — exposição e sensibilidade ",
         "aumentam a vulnerabilidade; capacidade de adaptação diminui. Cada variável é normalizada de 0 a 1 entre os concelhos e recebe peso pelo método da ",
         "entropia (mais peso para o que mais diferencia os concelhos). O índice vai de 0 a 1 e as classes são quintis: o resultado é ",
         tags$b("relativo"), " (compara os concelhos entre si)."),
  tags$p(tags$b("Dados. "), "INE, Censo 2021, extraídos pelo painel das publicações oficiais por concelho: «Quadros por Concelho 2021» (população por idade e sexo, ",
         "alfabetização, nível de instrução, deficiência) e «Parque habitacional e condições de vida — RGPH 2021» (edifícios, revestimento, cobertura, ",
         "estado de conservação, tipo de alojamento e infraestruturas básicas). A soma da população dos 22 concelhos confere com o total nacional (491 233)."),
  tags$p(tags$b("Adaptações. "), "Três variáveis do INGT não são publicadas por concelho (edificações usadas como moradia e empregos de baixa e alta qualificação) e ficam fora. ",
         "“Materiais pouco resistentes” usa a cobertura de palha, bidão ou outro material; “eletricidade pública” usa alojamentos com eletricidade; ",
         "analfabetismo usa a população de 6 anos ou mais; ensino secundário ou superior, a de 25 anos ou mais."),
  tags$p(class = "nota", "O INGT calculou o índice por zona e bairro, com Praia e Mindelo à parte; por isso os pesos aqui (por concelho) não são os mesmos do relatório."),
  tags$p(class = "fontes", fonte_link("INE — Censo 2021", "https://ine.cv/censos/2/censo-2021")))

## =============================================================================
## UI
## =============================================================================
ui <- page_navbar(
  id = "principal",
  title = div(class = "nav-brand", logos_ui(),
              div(div(class = "brand-t", "Monitoramento Clima e Saúde", tags$br(), "Cabo Verde"),
                  div(class = "brand-s", "Eventos climáticos por ilha e concelho"))),
  window_title = "Monitoramento Clima e Saúde — Cabo Verde",
  fillable = FALSE,
  theme = bs_theme(version = 5, bg = "#F1F5F9", fg = "#1E293B", primary = NAVY),
  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700;800&display=swap"),
      tags$style(HTML("body, .navbar, .card, .form-control, .selectize-input { font-family:'Inter','Segoe UI',Arial,sans-serif; }")),
      tags$style(HTML(css_painel)), tags$style(HTML(css_boletim)), tags$style(HTML(css_tv)), tags$script(HTML(js_tv))
    )
  ),
  ## ABA 1: VISAO NACIONAL (tela da TV da Sala): ilhas | mapa | alertas prioritarios, tudo numa tela 16:9.
  ## O botao "Modo TV" abre em tela cheia sem o menu (com logos e relogio). Clique num concelho para detalhar.
  nav_panel(
    title = "Nacional", value = "nacional",
    div(class = "tv-wrap",
        div(class = "tv-barra",
            div(class = "tv-barra-esq",
                div(class = "tv-logos", logos_ui()),
                div(div(class = "tv-t", "Situação Climática e Saúde · Cabo Verde"),
                    div(class = "tv-h", uiOutput("tv_hora", inline = TRUE)))),
            div(class = "tv-barra-dir",
                tags$span(class = "tv-relogio", textOutput("tv_clock", inline = TRUE)),
                tags$button(class = "btn-tv", onclick = "alternarModoTV()", "⛶ Modo TV"))),
        uiOutput("tv_topo"),
        div(class = "tv-corpo",
            div(class = "tv-painel",
                div(class = "tv-painel-h", tags$span("Situação por ilha e concelho"), tags$small("Eventos · Nível")),
                uiOutput("tv_ilhas", class = "tv-ilhas-grid")),
            div(class = "tv-painel",
                div(class = "tv-painel-h", tags$span("Mapa do arquipélago"), tags$small("22 concelhos")),
                div(class = "tv-mapa", leafletOutput("mapa_nacional", height = "100%"))),
            div(class = "tv-painel",
                div(class = "tv-painel-h", tags$span("Alertas prioritários"), tags$small("Nível · risco")),
                uiOutput("tv_prioritarios", class = "tv-prio-lista"))),
        uiOutput("tv_rodape")),
    div(class = "tv-extra", style = "margin-top:14px;",
        card(card_header("Eventos por concelho",
                         tags$span(class = "nota", style = "margin:0;", "Número = nível do evento · i = informativo · clique na linha para abrir o concelho")),
             uiOutput("tv_eventos")))
  ),

  ## ABA 2: CONCELHO (detalhe do concelho escolhido no topo, no mapa ou na visao nacional)
  nav_panel(
    title = "Concelho", value = "concelho",
    layout_columns(
      col_widths = c(5, 7),
      uiOutput("hero_bento"),
      card(
        card_header("Mapa de Monitoramento · Cabo Verde",
                    tags$span(class = "nota", style = "margin:0;", "Clique em um concelho para selecioná-lo")),
        leafletOutput("mini_mapa", height = 235)
      )
    ),
    uiOutput("tiles_eventos"),
    card(card_header("Previsão 7 dias"), uiOutput("previsao_7d_bento")),
    card(
      tags$details(
        tags$summary(class = "sb-titulo", style = "margin:0;cursor:pointer;", "Status das fontes de dados e legenda dos níveis"),
        layout_columns(
          col_widths = c(6, 6),
          div(div(class = "sb-titulo", "Fontes"), uiOutput("status_fontes")),
          div(div(class = "sb-titulo", "Níveis operacionais"), legenda_niveis)
        )
      )
    )
  ),

  nav_panel(
    "Previsão",
    navset_card_tab(
      nav_panel("7 dias", uiOutput("previsao_7d"), colapsavel(explica_7d)),
      nav_panel("72 horas", uiOutput("grafico_72h"), colapsavel(explica_72h)),
      nav_panel("Calor", uiOutput("grafico_calor"), colapsavel(explica_calor))
    )
  ),

  nav_panel(
    "Indicadores",
    do.call(navset_tab, unname(lapply(AXES, function(ax)
      nav_panel(title = paste(ax$icone, ax$evento), value = ax$id, axis_card_ui(ax)))))
  ),

  nav_panel(
    title = "Mapa", value = "Mapa e focos",
    card(card_header("Mapa dos concelhos"), leafletOutput("mapa_concelhos", height = 560),
         div(class = "nota", "Cor = nível sugerido. Círculos de 1 e 10 km no concelho selecionado (raios dos focos de calor)."),
         uiOutput("links_externos")),
    navset_card_tab(
      nav_panel("Nível por concelho", uiOutput("faixa_unidades")),
      nav_panel("Focos de calor — resumo", uiOutput("queimadas_resumo")),
      nav_panel("Focos de calor — tabela", DTOutput("queimadas_table"))
    )
  ),

  nav_panel(
    title = "Risco", value = "Matriz de risco",
    layout_columns(
      col_widths = c(7, 5),
      class = "align-items-start",
      card(card_header(textOutput("titulo_matriz", inline = TRUE)), uiOutput("matriz_risco")),
      card(card_header("Cálculo por evento"), DTOutput("risco_table", height = "auto", fill = FALSE), uiOutput("nota_impacto"),
           div(class = "sb-titulo", "Categorias de risco"), div(class = "leg-linha", legenda_risco))
    ),
    card(card_header("Panorama — NPR por concelho"), DTOutput("npr_unidades"))
  ),

  nav_panel(
    title = "Sargaço", value = "sargaco",
    ## Mapa na largura toda e mais alto
    card(card_header(textOutput("sarg_titulo", inline = TRUE),
                     tags$span(class = "nota", style = "margin:0;", "Clique no mar para ver o valor no ponto")),
         uiOutput("sarg_data_ui"),
         leafletOutput("sarg_mapa", height = 680),
         uiOutput("sarg_resumo_sat"),
         uiOutput("sarg_ponto")),
    ## Registro de encalhe na horizontal, abaixo do mapa
    card(card_header("Registrar encalhe"),
         layout_columns(
           col_widths = c(2, 2, 3, 2, 3),
           dateInput("sarg_data", "Data da observação", value = Sys.Date(), format = "dd/mm/yyyy", language = "pt-BR", width = "100%"),
           selectInput("sarg_conc", "Concelho", choices = CONCELHO_CHOICES, width = "100%"),
           textInput("sarg_local", "Praia ou local", width = "100%"),
           selectInput("sarg_odor", "Odor de ovo podre (gás sulfídrico)?", choices = c("Não informado", "Sim", "Não"), width = "100%"),
           selectInput("sarg_fonte", "Fonte da informação", choices = SARG_FONTES_REG, width = "100%")),
         layout_columns(
           col_widths = c(10, 2),
           textAreaInput("sarg_desc", "Descrição (quantidade, extensão, ações)", rows = 2, width = "100%"),
           div(style = "padding-top:30px;", actionButton("sarg_salvar", "Salvar registro", class = "btn-primary", width = "100%")))),
    card(card_header("Satélite: % do mar observado com sargaço detectado (média de 7 dias)",
                     tags$span(class = "nota", style = "margin:0;", "Copernicus Marine · passe o mouse nas barras")),
         uiOutput("sarg_serie")),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Encalhes registrados"), DTOutput("sarg_tabela"),
           div(style = "margin-top:8px;", actionButton("sarg_excluir", "Excluir selecionado", class = "btn-sm"),
               downloadButton("sarg_csv", "Exportar CSV", class = "btn-sm"))),
      card(card_header("Saúde: o que orientar"), sarg_saude_ui)
    ),
    card(card_header("Como ler e fontes"), sarg_explica_ui)
  ),

  nav_panel(
    title = "Vulnerabilidade", value = "vulnerabilidade",
    layout_columns(
      col_widths = c(5, 7),
      card(class = "mapa-cheio", card_header("Vulnerabilidade relativa por concelho"), leafletOutput("vuln_mapa", height = 560)),
      card(card_header("Ranking do índice (0 a 1) e o peso de cada dimensão",
                       tags$span(class = "nota", style = "margin:0;", "Censo 2021 (INE)")),
           uiOutput("vuln_ranking"))
    ),
    card(card_header("O que pesa em cada concelho",
                     tags$span(class = "nota", style = "margin:0;", "Cor mais escura = pior situação relativa entre os 22 concelhos")),
         uiOutput("vuln_heatmap")),
    layout_columns(
      col_widths = c(5, 7),
      card(card_header("Peso de cada variável (método da entropia)"), uiOutput("vuln_pesos_graf"), uiOutput("vuln_fora")),
      card(card_header("Método e fontes"), vuln_explica_ui,
           tags$details(class = "colapsa", tags$summary("Ver os dados por concelho (tabela)"), DTOutput("vuln_dados_tab")))
    )
  ),

  nav_panel(
    title = "Saúde", value = "clima_saude",
    uiOutput("cs_resumo"),
    
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Indicador de saúde por concelho",
                       tags$span(class = "nota", style = "margin:0;", "Cor da barra = nível climático de hoje no concelho")),
           selectInput("cs_indicador", NULL, width = "100%", choices = c(
             "IRA em menores de 5 anos (notificações por 10 mil crianças, 2022)" = "tx_ira_m5",
             "Diarreia em menores de 5 anos (notificações por 10 mil crianças, 2022)" = "tx_diarreia_m5",
             "Pneumonia, todas as idades (notificações por 10 mil hab., 2022)" = "tx_pneumonia",
             "Taxa bruta de mortalidade (por 1000 hab., 2022)" = "taxa_mort_1000",
             "População com 65 anos ou mais (%, 2021)" = "pct_65",
             "Alojamentos sem sanita ou latrina (%, 2021)" = "pct_sem_sanita",
             "Profissionais de saúde (por 10 mil hab., 2022)" = "efetivos_10mil")),
           uiOutput("cs_barras")),
      card(class = "mapa-cheio", card_header("Mapa do indicador"), leafletOutput("cs_mapa", height = 560))
    ),
    card(card_header("Nível de hoje × linha de base de saúde",
                     tags$span(class = "nota", style = "margin:0;", "Cor mais escura = valor mais alto entre os 22 concelhos · Censo 2021 (INE) · Relatório Estatístico 2022 (MS)")),
         uiOutput("cs_heatmap"), uiOutput("cs_nota_tabela"),
         tags$details(class = "colapsa", tags$summary("Ver como tabela"), DTOutput("cs_tabela"))),
    card(card_header("Notificações de 2022 por Delegacia de Saúde",
                     tags$span(class = "nota", style = "margin:0;", "Relatório Estatístico 2022, Tab. 46")),
         uiOutput("cs_notif_graf"),
         tags$details(class = "colapsa", tags$summary("Ver como tabela"), DTOutput("cs_notif"))),
    uiOutput("cs_eventos"),
    card(card_header("Fontes e limitações"),
         div(class = "explica", style = "border-top:none;margin-top:0;padding-top:0;",
             tags$ul(
               tags$li("Ministério da Saúde de Cabo Verde — Relatório Estatístico 2022: Tab. 46 (casos notificados de doenças prioritárias por Delegacia de Saúde), Tab. 27 e 42 (óbitos por concelho e causa), Tab. 154 (efetivos de saúde por concelho), Tab. 175 (estruturas de saúde). É o relatório mais recente publicado no site do Ministério."),
               tags$li("INE — Censo 2021 (população por idade, usada como denominador das taxas)."),
               tags$li("PNASMC 2023–2027 e Banco Mundial, CCDR Cabo Verde (2025): associação entre eventos climáticos e agravos.")),
             tags$p("Limitações: dados de saúde de 2022 servem de linha de base (o painel não recebe notificações em tempo real). As notificações são por Delegacia de Saúde; ",
                    "Ribeira Grande de Santiago, São Salvador do Mundo e Santa Catarina do Fogo não tinham delegacia própria em 2022 e foram associados, pelo painel, à delegacia vizinha ",
                    "(Praia, Santa Catarina e São Filipe) — associação a confirmar com o INSP. As taxas são calculadas pelo painel com a população do Censo 2021 e podem diferir das do relatório."),
             tags$p(class = "fontes", fonte_link("Ministério da Saúde — Relatórios Estatísticos", "https://minsaude.gov.cv/documentos-geral/#all_0-114-relatorio-estatistico"), " · ",
                    fonte_link("INE — Censo 2021", "https://ine.cv/censos/2/censo-2021"), " · ",
                    fonte_link("OMS — dados de Cabo Verde", "https://data.who.int/countries/132"))))
  ),

  nav_panel(
    "Boletim",
    layout_columns(
      col_widths = c(3, 9),
      card(card_header("Gerar boletim"),
           selectInput("bol_unid", "Concelho", choices = c("Todos os concelhos" = "todas", CONCELHO_CHOICES),
                       selected = "todas", width = "100%"),
           textInput("bol_num", "Número da edição (opcional)", placeholder = "ex.: 12/2026", width = "100%"),
           textAreaInput("bol_obs", "Observações da Sala de Situação (opcional)",
                         rows = 6, width = "100%",
                         placeholder = "Ex.: reforçar hidratação nas atividades ao ar livre; acompanhar foco a leste do concelho..."),
           downloadButton("bol_download", "Baixar boletim", class = "btn-primary"),
           div(class = "nota", "O boletim é baixado em HTML. Abra no navegador (Chrome ou Edge), use Ctrl+P, escolha ",
               "“Salvar como PDF”, papel A4, margens “Nenhuma” e marque “Gráficos de plano de fundo”.")),
      card(card_header("Prévia do boletim"), div(class = "bol-prev", uiOutput("bol_previa")))
    )
  ),

  nav_menu(
    "Mais",
    nav_panel("Metodologia", card(card_header("Metodologia"), metodologia_ui)),
    nav_panel(
      "Registro",
      card(card_header("Registro de leituras (auditável)"),
           div(downloadButton("download_csv", "Exportar CSV", class = "btn-sm"),
               actionButton("clear_log", "Limpar registro", class = "btn-sm")),
           DTOutput("log_table"))
    )
  ),

 

  nav_spacer(),
  ## Concelho e relogio no canto direito do menu (empilhados); o concelho some nas abas de todos os concelhos
  nav_item(div(class = "nav-seletor nav-direita",
               selectInput("unidade_id", label = NULL, choices = CONCELHO_CHOICES, selected = "praia"),
               span(class = "relogio", textOutput("clock", inline = TRUE)))),
  
  footer = tags$footer(class = "rodape",
                       elaboracao_ui(36), tags$br(),
                       "Ferramenta de apoio à decisão; não substitui os avisos oficiais do INMG nem as decisões das autoridades de saúde.")
)



## =============================================================================
## SERVER
## =============================================================================
server <- function(input, output, session) {

  rv <- reactiveValues(
    readings = load_readings(), log = load_log(),
    queimadas = NULL, queimadas_erro = NULL,
    prev = list(), prev_em = NULL,
    sarg = load_sarg(), sarg_data = NULL, sarg_inicio = NULL, sarg_erro = NULL, sarg_ponto = NULL
  )
  last_auto <- LAST_AUTO

  add_log_entry <- function(uid, indicador, origem, level, detalhe = "") {
    entry <- data.frame(data_hora = fmt_time(Sys.time()), unidade = if (is.na(uid)) "Todos" else nome_unidade(uid),
                        indicador = indicador, origem = origem, nivel = if (valido_nivel(level)) nivel_label(level) else "—",
                        detalhe = detalhe, stringsAsFactors = FALSE)
    lg <- rbind(entry, load_log()[, names(empty_log()), drop = FALSE])
    if (nrow(lg) > 2000) lg <- lg[seq_len(2000), ]
    rv$log <- lg
    save_log(lg)
  }

  ## ------------------------------------------------------------ coletas
  ## Cada coleta e protegida: um erro vira aviso na tela e no console, mas
  ## nao derruba a sessao. As coletas comecam escalonadas (1 s, 2 s, ...),
  ## para o painel aparecer antes de as consultas lentas terminarem.
  seguro <- function(nome, f) {
    tryCatch(f(), error = function(e) {
      message("[Painel Cabo Verde] Falha em ", nome, ": ", conditionMessage(e))
      showNotification(paste0("Falha temporária em ", nome, ". O painel segue com o último dado disponível."),
                       type = "warning", duration = 6)
      NULL
    })
  }
  agendar <- function(atraso_s, intervalo_min, nome, f) {
    primeiro <- TRUE
    observe({
      if (primeiro) { primeiro <<- FALSE; invalidateLater(atraso_s * 1000, session); return() }
      invalidateLater(intervalo_min * 60 * 1000, session)
      isolate(seguro(nome, f))
    })
  }

  agendar(1, 60, "NASA FIRMS (focos de calor)", function() {
    tryCatch({ rv$queimadas <- com_cache("firms", 55, obter_focos); rv$queimadas_erro <- NULL },
             error = function(e) rv$queimadas_erro <- conditionMessage(e))
  })

  agendar(4, 60, "previsão Open-Meteo/CAMS", function() {
    novo <- com_cache("previsoes", 55, obter_previsoes)
    antigo <- rv$prev
    for (uid in names(novo)) for (k in c("prev", "cams", "clima")) {
      if (is.null(novo[[uid]][[k]]) && !is.null(antigo[[uid]][[k]])) novo[[uid]][[k]] <- antigo[[uid]][[k]]
    }
    rv$prev <- novo; rv$prev_em <- as.POSIXct(Sys.time(), tz = TZ_CV)
  })

  output$clock <- renderText({ invalidateLater(30000, session); format(Sys.time(), "%d/%m/%Y %H:%M", tz = TZ_CV) })

  ## ------------------------------------------------------------ estado
  estado <- reactive({
    qdf <- rv$queimadas; pv <- rv$prev; rd <- rv$readings; sreg <- rv$sarg
    hoje <- hoje_cv()
    linhas <- list()
    calc_auto <- function(uid) {
      p <- pv[[uid]]; di <- p$prev$diario; clima <- p$clima
      ## Aviso oficial do INMG: ainda nao integrado (aparece como lembrete no detalhe).
      inm <- function(aid) {
        list(nome = "Aviso oficial INMG", nivel = NA_character_,
             texto = "Ainda não integrado (INMG sem API pública; acesso a acordar).")
      }
      tx <- classificar_onda_tmax(di, clima, hoje)
      eh <- classificar_ehf(di, clima, hoje)
      ut <- classificar_utci(di, hoje)
      hi <- classificar_heat_index(di, hoje)
      um <- classificar_umidade(di, clima, hoje)
      te <- classificar_tempestade(di, hoje)
      ar <- classificar_ar(p$cams, hoje)
      sg <- classificar_sargaco(sreg, uid, hoje)
      auto <- list(
        calor = combinar(list(inm("calor"), c(list(nome = "Onda de calor (Tmáx)"), tx),
                              c(list(nome = "EHF"), eh), c(list(nome = "UTCI"), ut),
                              c(list(nome = "Índice de calor"), hi)),
                         paste(tx$resumo, ut$resumo, eh$resumo, hi$resumo, sep = " · ")),
        umidade = combinar(list(inm("umidade"), c(list(nome = "UR mínima (concelho)"), um)), um$resumo),
        chuva = combinar(list(inm("chuva"), c(list(nome = "Chuva e vento (concelho)"), te)), te$resumo),
        ar = list(nivel = ar$nivel, detalhe = ar$texto, resumo = ar$resumo),
        sargaco = combinar(list(c(list(nome = "Registro de encalhes (Sala)"), sg)), sg$resumo)
      )
      q <- if (!is.null(qdf)) qdf[qdf$id == uid, , drop = FALSE] else NULL
      auto$incendio <- if (!is.null(q) && nrow(q) == 1) list(
        nivel = q$nivel_automatico,
        detalhe = if (is.na(q$foco_mais_proximo_km)) "Nenhum foco detectado no arquipélago nas últimas 24 h (NASA FIRMS)." else
          paste0("Foco mais próximo a ", fmt_val(q$foco_mais_proximo_km, 1, " km"), "; focos em 1/5/10 km: ",
                 q$n_focos_1km, "/", q$n_focos_5km, "/", q$n_focos_10km, " (últimas 24 h)."),
        resumo = if (is.na(q$foco_mais_proximo_km)) "Sem focos (24 h)" else paste0("Foco a ", fmt_val(q$foco_mais_proximo_km, 1, " km"))
      ) else list(nivel = NA_character_,
                detalhe = paste0("NASA FIRMS sem leitura", if (!is.null(rv$queimadas_erro)) paste0(": ", rv$queimadas_erro) else "", "."),
                resumo = "sem dado")

      auto
    }
    for (uid in CONCELHOS$id) {
      auto <- tryCatch(calc_auto(uid), error = function(e) {
        message("[Painel Cabo Verde] Erro ao classificar ", uid, ": ", conditionMessage(e))
        setNames(lapply(AXIS_IDS, function(a) list(nivel = NA_character_,
                 detalhe = paste("Erro no cálculo:", conditionMessage(e)), resumo = "erro")), AXIS_IDS)
      })
      for (aid in AXIS_IDS) {
        modo <- get_modo(rd, uid, aid); a <- auto[[aid]]
        n_auto <- as.character(a$nivel %||% NA_character_)
        linhas[[length(linhas) + 1]] <- data.frame(
          id = uid, eixo = aid, modo = modo, nivel_auto = n_auto,
          nivel = if (modo %in% LEVELS) modo else n_auto,
          detalhe = as.character(a$detalhe %||% ""), resumo = as.character(a$resumo %||% ""),
          stringsAsFactors = FALSE)
      }
    }
    do.call(rbind, linhas)
  })

  niveis_unidade <- function(df, uid) { x <- df[df$id == uid, ]; setNames(as.list(x$nivel), x$eixo) }
  linha <- function(df, uid, aid) df[df$id == uid & df$eixo == aid, , drop = FALSE]

  risco_unidade <- reactive({ req(input$unidade_id); calcular_risco(niveis_unidade(estado(), input$unidade_id)) })

  panorama <- reactive({
    df <- estado()
    do.call(rbind, lapply(CONCELHOS$id, function(uid) {
      nvl <- niveis_unidade(df, uid); r <- resumo_npr(calcular_risco(nvl))
      data.frame(id = uid, Unidade = nome_unidade(uid), nivel = pior_nivel(unlist(nvl)),
                 npr = r$npr, categoria = r$categoria,
                 dominante = if (length(r$dominantes)) paste(r$dominantes, collapse = ", ") else "—",
                 completude = paste0(r$n_validos, "/", r$n_total), stringsAsFactors = FALSE)
    }))
  })

  ## Log automatico: so registra mudanca entre duas leituras validas.
  observe({
    df <- tryCatch(estado(), error = function(e) NULL)
    if (is.null(df)) return()
    for (k in seq_len(nrow(df))) {
      chave <- paste(df$id[k], df$eixo[k]); novo <- df$nivel_auto[k]
      antigo <- if (exists(chave, envir = last_auto, inherits = FALSE)) get(chave, envir = last_auto) else NA
      if (!is.na(antigo) && !is.na(novo) && !identical(antigo, novo)) {
        isolate(add_log_entry(df$id[k], AXES[[df$eixo[k]]]$evento, "automático", novo, df$detalhe[k]))
      }
      if (!is.na(novo)) assign(chave, novo, envir = last_auto)
    }
  })



  ## ------------------------------------------------------------ fontes
  output$status_fontes <- renderUI({
    item <- function(nome, em, erro) {
      cor <- if (!is.null(erro)) "#c00000" else if (is.null(em)) "#ffa51f" else "#27500a"
      txt <- if (!is.null(erro)) "falha" else if (is.null(em)) "aguardando" else format(em, "%d/%m %H:%M")
      div(class = "fonte-st", tags$span(style = sprintf("color:%s;", cor), "● "), tags$b(nome), " ", txt)
    }
    q_em <- if (!is.null(rv$queimadas)) rv$queimadas$executado_em[1] else NULL
    cs <- status_climatologia()
    tagList(item("NASA FIRMS (focos)", q_em, rv$queimadas_erro),
            item("Open-Meteo / CAMS", rv$prev_em, NULL),
            div(class = "fonte-st", tags$span(style = sprintf("color:%s;", if (!is.null(rv$sarg_erro)) "#c00000" else if (is.null(rv$sarg_data)) "#ffa51f" else "#27500a"), "● "),
                tags$b("Copernicus Marine (sargaço)"), " ",
                if (!is.null(rv$sarg_erro)) "falha" else if (is.null(rv$sarg_data)) "aguardando" else paste0("semana até ", format(rv$sarg_data, "%d/%m"))),
            div(class = "fonte-st", tags$span(style = sprintf("color:%s;", if (cs$n_era5 < cs$n) "#c00000" else "#27500a"), "● "),
                tags$b("Climatologia ERA5"), " ", cs$n_era5, "/", cs$n, " concelhos",
                if (cs$n_era5 < cs$n) " (rodar migrar_climatologia_era5() no Console)" else ""),
            div(class = "fonte-st", tags$span(style = "color:#8A938D;", "● "), tags$b("Avisos INMG"), " não integrado"))
  })

  ## ------------------------------------------------------------ situacao atual
  nomes_eventos <- function(ids) paste(vapply(ids, function(a) AXES[[a]]$evento, ""), collapse = ", ")

  ## ------------------------------------------------------------ Bento Grid (tela inicial)
  output$hero_bento <- renderUI({
    req(input$unidade_id)
    uid <- input$unidade_id
    df <- estado(); x <- df[df$id == uid, ]
    top <- pior_nivel(x$nivel)
    esc <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
    u_info <- CONCELHOS[CONCELHOS$id == uid, ]

    p <- rv$prev[[uid]]$prev
    hoje <- hoje_cv()
    t_agora <- NA_real_; u_agora <- NA_real_; tmin <- NA_real_; tmax <- NA_real_; utci_m <- NA_real_; uv_m <- NA_real_
    cod_agora <- NA_real_; noite_agora <- FALSE; prox <- NULL
    if (!is.null(p)) {
      k <- which.min(abs(as.numeric(difftime(p$horario$hora, Sys.time(), units = "mins"))))
      t_agora <- p$horario$temp[k]; u_agora <- p$horario$ur[k]
      cod_agora <- p$horario$cod[k]; noite_agora <- isTRUE(p$horario$sw[k] <= 0)
      ## proximas horas: 6 faixas de 3 em 3 h a partir de agora
      kk <- k + seq(3, 18, by = 3); kk <- kk[kk <= nrow(p$horario)]
      prox <- p$horario[kk, ]
      di <- p$diario[p$diario$data == hoje, ]
      if (nrow(di)) { tmin <- di$tmin[1]; tmax <- di$tmax[1]; utci_m <- di$utci_max[1]; uv_m <- di$uv_max[1] }
    }

    div(class = "bento-hero",
        div(class = "hero-top",
            div(
              div(style = "display:flex; align-items:center; gap:14px;",
                  div(style = "font-size:3rem; line-height:1;", icone_tempo(cod_agora, noite_agora)),
                  div(class = "hero-temp", fmt_val(t_agora, 0, "°C"))),
              div(class = "hero-sub", texto_tempo(cod_agora)),
              div(class = "hero-sub", paste0("Mín ", fmt_val(tmin, 0, "°"), " · Máx ", fmt_val(tmax, 0, "°")),
                  " · estimado (modelo)")
            ),
            div(style = "text-align:right;",
                div(class = "hero-loc", paste0(u_info$unidade, " (", u_info$ilha, ")")),
                badge_nivel(top),
                div(class = "hero-sub", style = "margin-top:6px;",
                    if (length(esc)) paste0(length(esc), " de ", sum(x$eixo %in% AXIS_RISCO), " com nível ≥ 1") else "Todos no nível 0 (rotina)")
            )
        ),
        if (!is.null(prox) && nrow(prox))
          div(class = "hero-horas",
              lapply(seq_len(nrow(prox)), function(i) div(class = "hero-h",
                                                          div(class = "hero-m-lab", format(prox$hora[i], "%Hh", tz = TZ_CV)),
                                                          div(style = "font-size:1.5rem; line-height:1.3;", icone_tempo(prox$cod[i], isTRUE(prox$sw[i] <= 0))),
                                                          div(class = "hero-m-val", fmt_val(prox$temp[i], 0, "°"))))),
        div(class = "hero-metrics",
            div(div(class = "hero-m-lab", "Umidade"), div(class = "hero-m-val", fmt_val(u_agora, 0, "%"))),
            div(div(class = "hero-m-lab", "UTCI máx."), div(class = "hero-m-val", fmt_val(utci_m, 0, "°C"))),
            div(div(class = "hero-m-lab", "Índice UV"), div(class = "hero-m-val", fmt_val(uv_m, 0))),
            div(div(class = "hero-m-lab", "Atualizado"), div(class = "hero-m-val", format(rv$prev_em %||% Sys.time(), "%H:%M", tz = TZ_CV)))
        )
    )
  })

  output$mini_mapa <- renderLeaflet({
    req(input$unidade_id)
    df <- estado()
    m <- as.data.frame(CONCELHOS)
    m$nivel <- vapply(m$id, function(uid) pior_nivel(df$nivel[df$id == uid]), "")
    m$cor <- vapply(m$nivel, nivel_cor, "")
    m$selecionado <- m$id == input$unidade_id

    leaflet(m, options = leafletOptions(zoomControl = FALSE, attributionControl = FALSE)) |>
      addTiles() |>   ## OpenStreetMap (o CartoDB passou a exigir chave de API)
      setView(lng = m$lon[m$selecionado][1], lat = m$lat[m$selecionado][1], zoom = 13) |>   ## zoom no concelho escolhido
      addCircleMarkers(
        ~lon, ~lat, layerId = ~id,
        radius = ~ifelse(selecionado, 10, 6),
        color = ~ifelse(selecionado, "#003366", "#ffffff"),
        weight = ~ifelse(selecionado, 3, 1.5),
        fillColor = ~cor, fillOpacity = 0.92,
        label = ~paste0(unidade, " — ", vapply(nivel, nivel_label, ""))
      )
  })

  ## Clicar no minimapa atualiza o concelho selecionado
  observeEvent(input$mini_mapa_marker_click, {
    clk <- input$mini_mapa_marker_click
    if (!is.null(clk$id) && clk$id %in% CONCELHOS$id) {
      updateSelectInput(session, "unidade_id", selected = clk$id)
    }
  })

  output$previsao_7d_bento <- renderUI({
    req(input$unidade_id)
    p <- rv$prev[[input$unidade_id]]
    if (is.null(p$prev)) return(div(class = "nota", "Carregando previsão…"))
    hoje <- hoje_cv()
    d <- p$prev$diario[p$prev$diario$data >= hoje & p$prev$diario$data <= hoje + 6, ]
    w <- vento_criterio(d)
    p90 <- p90_do_dia(p$clima, d$data, "p90_tmax")
    df_est <- estado(); nivel_hoje <- pior_nivel(df_est$nivel[df_est$id == input$unidade_id])

    div(class = "fc-bento", lapply(seq_len(nrow(d)), function(k) {
      lv <- pior_nivel(c(nivel_tempestade_dia(d$chuva_max_h[k], d$chuva_dia[k], w[k]),
                         if (is.finite(p90[k]) && is.finite(d$tmax[k]) && d$tmax[k] > p90[k]) "alerta" else NA))
      if (d$data[k] == hoje) lv <- nivel_hoje
      div(class = paste("fc-b-day", if (d$data[k] == hoje) "hoje" else ""),
          style = sprintf("border-top-color:%s;", nivel_cor(lv)),
          div(class = "fc-b-date", if (d$data[k] == hoje) "Hoje" else DIAS_SEMANA[as.POSIXlt(d$data[k])$wday + 1]),
          div(class = "fc-b-tmax", fmt_val(d$tmax[k], 0, "°")),
          div(class = "fc-b-tmin", fmt_val(d$tmin[k], 0, "°")),
          div(class = "fc-b-meta", "💧 ", fmt_val(d$ur_min[k], 0, "%")),
          div(class = "fc-b-meta", "🌧️ ", fmt_val(d$chuva_dia[k], 0, "mm")))
    }))
  })

  
  output$tiles_eventos <- renderUI({
    req(input$unidade_id)
    df <- estado()
    div(class = "tiles", lapply(AXIS_IDS, function(aid) {
      x <- linha(df, input$unidade_id, aid)
      div(class = "tile", style = sprintf("border-left-color:%s;", nivel_cor(x$nivel)),
          div(class = "tile-top", AXES[[aid]]$icone, " ", AXES[[aid]]$evento),
          badge_evento(aid, x$nivel, x$resumo),
          div(class = "tile-val", x$resumo),
          if (x$modo %in% LEVELS) div(class = "tile-man", "Sobreposição manual") else NULL,
          tags$details(class = "tile-src", tags$summary("Fontes"), AXES[[aid]]$fontes))
    }))
  })

  ## Visao geral das unidades (somente leitura; a escolha do concelho fica no topo)
  output$faixa_unidades <- renderUI({
    df <- estado()
    div(class = "unid-grid", lapply(CONCELHOS$id, function(uid) {
      x <- df[df$id == uid, ]; top <- pior_nivel(x$nivel)
      det <- x$eixo[!is.na(x$nivel) & x$nivel %in% top & !top %in% "rotina"]
      div(class = "unid", style = sprintf("background:%s;color:%s;", nivel_cor(top), nivel_txt(top)),
          div(class = "n", nome_unidade(uid)), div(class = "s", nivel_label(top)),
          div(class = "s", if (length(det)) nomes_eventos(det) else "—"))
    }))
  })

  output$queimadas_resumo <- renderUI({
    q <- rv$queimadas
    if (is.null(q)) return(div(class = "nota", if (!is.null(rv$queimadas_erro)) paste0("NASA FIRMS indisponível: ", rv$queimadas_erro) else "Buscando focos do NASA FIRMS…"))
    tagList(
      tags$table(class = "q-tab",
        tags$tr(tags$th("Concelho"), tags$th("Foco mais próximo"), tags$th("Focos ≤ 10 km"), tags$th("Nível")),
        lapply(seq_len(nrow(q)), function(i) tags$tr(
          tags$td(q$unidade[i]), tags$td(fmt_val(q$foco_mais_proximo_km[i], 1, " km")),
          tags$td(q$n_focos_10km[i]), tags$td(badge_nivel(q$nivel_automatico[i]))))),
      div(class = "nota", paste0("Focos do NASA FIRMS nas últimas 24 h (consulta de ", format(q$executado_em[1], "%d/%m %H:%M", tz = TZ_CV), ")",
                                 ". Raios provisórios: até 10 km nível 1; até 1 km nível 2."))
    )
  })


  ## ------------------------------------------------------------ matriz
  output$titulo_matriz <- renderText(paste0("Matriz de risco 4 × 4 — ", nome_unidade(input$unidade_id)))

  output$matriz_risco <- renderUI({
    rdf <- risco_unidade()
    abrev <- c(calor = "Calor", umidade = "Umidade", incendio = "Focos", ar = "Ar", chuva = "Tempestade", sargaco = "Sargaço")
    tagList(
      tags$table(class = "rm-table",
        tags$tr(tags$th("P ↓ / I →"), lapply(1:4, function(i) tags$th(paste0(i, " · ", IMPACTO_LABEL[i])))),
        lapply(4:1, function(p) tags$tr(
          tags$th(paste0(p, " · ", POSSIB_LABEL[p])),
          lapply(1:4, function(i) {
            ct <- categoria_risco(p * i)
            ev <- rdf$eixo[!is.na(rdf$P) & rdf$P == p & rdf$I == i]
            tags$td(class = "cel", style = sprintf("background:%s;color:%s;", RISCO_COR[[ct]], RISCO_TXT[[ct]]),
                    p * i, tags$small(ct), lapply(ev, function(a) tags$span(class = "rm-chip", abrev[[a]])))
          })))),
      div(class = "nota", "Faixas provisórias: Baixo 1–4 · Moderado 6–8 · Alto 9–12 · Muito alto 16. ",
          "Eventos sem leitura e eventos só informativos (umidade, sargaço) não entram na matriz.")
    )
  })

  output$risco_table <- renderDT({
    rdf <- risco_unidade()
    tab <- data.frame(Evento = rdf$evento, `Nível` = vapply(rdf$nivel, nivel_label, ""),
                      P = ifelse(is.na(rdf$P), "—", rdf$P), I = rdf$I,
                      NR = ifelse(is.na(rdf$NR), "—", rdf$NR),
                      Categoria = ifelse(is.na(rdf$categoria), "Sem leitura", rdf$categoria),
                      check.names = FALSE, stringsAsFactors = FALSE)
    tab <- tab[order(-suppressWarnings(as.numeric(tab$NR)), na.last = TRUE), ]
    datatable(tab, rownames = FALSE, fillContainer = FALSE,
              options = list(dom = "t", ordering = FALSE)) |>
      formatStyle("Categoria", backgroundColor = styleEqual(names(RISCO_COR), unname(RISCO_COR)),
                  color = styleEqual(names(RISCO_TXT), unname(RISCO_TXT)), fontWeight = "bold")
  })

  output$nota_impacto <- renderUI({
    div(class = "nota",
        tags$b("Como P e I são obtidos (automático): "),
        "P vem do nível de cada evento (nível 0 = 1 … nível 3 = 4). ",
        "I é o impacto de referência fixo de cada evento (maior consequência plausível); valores provisórios, a validar com o INMG, o INSP e a Proteção Civil.")
  })

  ## ------------------------------------------------------------ previsao
  output$previsao_7d <- renderUI({
    req(input$unidade_id)
    p <- rv$prev[[input$unidade_id]]
    if (is.null(p$prev)) return(div(class = "nota", "Buscando previsão para o concelho…"))
    hoje <- hoje_cv()
    d <- p$prev$diario[p$prev$diario$data >= hoje & p$prev$diario$data <= hoje + 6, ]
    w <- vento_criterio(d)
    p90 <- p90_do_dia(p$clima, d$data, "p90_tmax")
    cams_d <- p$cams$diario
    df_est <- estado(); nivel_hoje <- pior_nivel(df_est$nivel[df_est$id == input$unidade_id])
    div(class = "fc-grid", lapply(seq_len(nrow(d)), function(k) {
      lv <- pior_nivel(c(nivel_tempestade_dia(d$chuva_max_h[k], d$chuva_dia[k], w[k]),
                         if (UTCI_DEFINE_NIVEL) nivel_utci(if (!is.null(d$utci_sust)) d$utci_sust[k] else d$utci_max[k]) else NA,
                         if (is.finite(p90[k]) && is.finite(d$tmax[k]) && d$tmax[k] > p90[k]) "alerta" else NA))
      if (d$data[k] == hoje) lv <- nivel_hoje
      pm <- if (!is.null(cams_d)) cams_d$pm25[match(d$data[k], cams_d$data)] else NA
      div(class = paste("fc-day", if (d$data[k] == hoje) "hoje" else ""),
          style = sprintf("border-top-color:%s;", nivel_cor(lv)),
          div(class = "fc-date", if (d$data[k] == hoje) "Hoje" else fmt_dia(d$data[k])),
          div(class = "fc-t", fmt_val(d$tmax[k], 0, "°"), tags$small(" / ", fmt_val(d$tmin[k], 0, "°"))),
          div("💧 ", fmt_val(d$ur_min[k], 0, "%")),
          div("🥵 UTCI ", fmt_val(if (!is.null(d$utci_sust)) d$utci_sust[k] else d$utci_max[k], 0, "°"), " (3 h)"),
          div("🌧️ ", fmt_val(d$chuva_dia[k], 0, " mm"), " · ", fmt_val(d$prob[k], 0, "%")),
          div("💨 ", fmt_val(w[k], 0, " km/h")),
          if (is.finite(pm)) div("🌫️ ", fmt_val(pm, 0, " µg/m³")) else NULL,
          badge_nivel(lv))
    }))
  })

  output$grafico_72h <- renderUI({
    req(input$unidade_id)
    p <- rv$prev[[input$unidade_id]]$prev
    if (is.null(p)) return(div(class = "nota", "Previsão horária ainda não disponível."))
    agora <- Sys.time()
    h <- p$horario[p$horario$hora >= agora - 3600 & p$horario$hora <= agora + 72 * 3600, ]
    if (sum(is.finite(h$temp)) < 3) return(div(class = "nota", "Sem dados horários suficientes."))
    x <- as.numeric(h$hora)
    mk <- which(as.integer(format(h$hora, "%H", tz = TZ_CV)) %% 12 == 0)
    xt <- x[mk]; xl <- format(h$hora[mk], "%d/%m %Hh", tz = TZ_CV)
    tagList(
      svg_painel(x, list(list(y = h$temp, cor = "#c00000", lwd = 3.5),
                         list(y = h$sens, cor = "#c00000", lwd = 2.5, tracejado = TRUE)),
                 xticks = xt, xlabs = xl, ylab = "°C", vline = list(x = as.numeric(agora), rot = "agora"),
                 legenda = list(list(rot = "Temperatura", cor = "#c00000"),
                                list(rot = "Sensação térmica", cor = "#c00000", tracejado = TRUE)), h = 210),
      svg_painel(x, list(list(y = h$ur, cor = "#1F6FA3", lwd = 3.5)), ylim = c(0, 100),
                 xticks = xt, xlabs = xl, ylab = "UR %",
                 hlines = {   ## P10 local da UR minima para hoje (referencia, nao e limiar de nivel)
                   p10 <- p10_ur_do_dia(rv$prev[[input$unidade_id]]$clima, hoje_cv())
                   if (is.finite(p10)) list(list(y = p10, cor = "#e08a00", rot = paste0("P10 local ", round(p10), "%"))) else list()
                 },
                 vline = list(x = as.numeric(agora), rot = ""),
                 legenda = list(list(rot = "Umidade relativa", cor = "#1F6FA3")), h = 190)
    )
  })
  
  output$grafico_calor <- renderUI({
    req(input$unidade_id)
    p <- rv$prev[[input$unidade_id]]; di <- p$prev$diario; clima <- p$clima
    if (is.null(di)) return(div(class = "nota", "Previsão ainda não disponível."))
    hoje <- hoje_cv(); sel <- di$data >= hoje - 10
    d <- di[sel, ]
    if (sum(is.finite(d$tmax)) < 3) return(div(class = "nota", "Sem dados suficientes."))
    lim <- p90_do_dia(clima, d$data, "p90_tmax")
    ehf <- if (!is.null(clima)) calcular_ehf_serie((di$tmax + di$tmin) / 2, clima$t95)[sel] else rep(NA_real_, nrow(d))
    x <- as.numeric(d$data)
    k <- seq(1, length(x), by = if (length(x) > 12) 2 else 1)
    xt <- x[k]; xl <- format(d$data[k], "%d/%m")
    linhas_ehf <- list()
    if (!is.null(clima) && is.finite(clima$ehf85)) {
      linhas_ehf <- list(list(y = clima$ehf85, cor = "#c00000", rot = "EHF85"))
      if (any(ehf > clima$ehf85, na.rm = TRUE))
        linhas_ehf <- c(linhas_ehf, list(list(y = 3 * clima$ehf85, cor = "#351c75", rot = "3 × EHF85")))
    }
    tagList(
      if (is.null(clima$vies)) div(class = "nota", style = "color:#c00000;",
                                   "Viés previsão × ERA5 indisponível no momento (limite da API): o P90 abaixo está sem correção e não deve ser usado para avaliar o calor."),
      svg_painel(x, list(list(y = d$tmax, cor = "#c00000", lwd = 3.5, pontos = TRUE),
                         list(y = lim, cor = "#7a2500", lwd = 2.5, tracejado = TRUE),
                         list(y = d$utci_max, cor = "#351c75", lwd = 2, tracejado = TRUE),
                         list(y = d$utci_sust, cor = "#351c75", lwd = 3.5, pontos = TRUE)),
                 xticks = xt, xlabs = xl, ylab = "°C", vline = list(x = as.numeric(hoje), rot = "hoje"),
                 legenda = list(list(rot = "Tmáx", cor = "#c00000"),
                                list(rot = "P90 local", cor = "#7a2500", tracejado = TRUE),
                                list(rot = "UTCI pico", cor = "#351c75", tracejado = TRUE),
                                list(rot = paste0("UTCI ", UTCI_HORAS_MIN, " h"), cor = "#351c75")), h = 220),
      if (any(is.finite(ehf)))
        svg_painel(x, barras = list(y = ehf, cores = ifelse(is.finite(ehf) & ehf > 0, "#ffa51f", "#C9D3CC")),
                   xticks = xt, xlabs = xl, ylab = "EHF", hlines = linhas_ehf,
                   vline = list(x = as.numeric(hoje), rot = ""), h = 170)
      else div(class = "nota", "EHF indisponível (sem climatologia).")
    )
  })


  ## ------------------------------------------------------------ indicadores
  observeEvent(input$unidade_id, {
    for (aid in AXIS_IDS) updateSelectInput(session, paste0("modo_", aid),
                                            selected = get_modo(isolate(rv$readings), input$unidade_id, aid))
  })

  lapply(AXIS_IDS, function(aid) {
    in_id <- paste0("modo_", aid)
    observeEvent(input[[in_id]], {
      uid <- input$unidade_id; req(uid); modo <- input[[in_id]]
      if (identical(modo, get_modo(rv$readings, uid, aid))) return()
      rv$readings <- set_modo(rv$readings, uid, aid, modo); save_readings(rv$readings)
      x <- linha(isolate(estado()), uid, aid)
      if (identical(modo, "automatico")) add_log_entry(uid, AXES[[aid]]$evento, "automático (retorno)", x$nivel_auto, "Retorno ao modo automático.")
      else add_log_entry(uid, AXES[[aid]]$evento, "manual/validado", modo,
                         paste0("Sobreposição manual; automático indicava ", nivel_label(x$nivel_auto), "."))
    }, ignoreInit = TRUE)

    output[[paste0("badge_", aid)]] <- renderUI({ req(input$unidade_id); x <- linha(estado(), input$unidade_id, aid); badge_evento(aid, x$nivel, x$resumo) })

    output[[paste0("auto_box_", aid)]] <- renderUI({
      req(input$unidade_id)
      x <- linha(estado(), input$unidade_id, aid)
      tagList(div(tags$b("Leitura automática: "),
                  if (aid %in% EVENTOS_INFO && is.na(x$nivel_auto)) "Informativo (não define nível)" else nivel_label(x$nivel_auto)),
              tags$ul(class = "det", lapply(strsplit(x$detalhe, " || ", fixed = TRUE)[[1]], tags$li)))
    })

    output[[paste0("updated_", aid)]] <- renderUI({
      req(input$unidade_id)
      modo <- get_modo(rv$readings, input$unidade_id, aid)
      div(class = "nota", if (identical(modo, "automatico")) "Modo automático." else
        paste0("Decisão manual: ", nivel_label(modo), " · ", fmt_time(get_modo_data(rv$readings, input$unidade_id, aid))))
    })
    NULL
  })

  ## ------------------------------------------------------------ unidades e mapa
  output$mapa_concelhos <- renderLeaflet({
    req(input$unidade_id)
    df <- estado()
    m <- as.data.frame(CONCELHOS)
    m$nivel <- vapply(m$id, function(uid) pior_nivel(df$nivel[df$id == uid]), "")
    m$cor <- vapply(m$nivel, nivel_cor, "")
    sel <- m[m$id == input$unidade_id, ]
    mapa <- leaflet(m) |> addTiles()
    mapa |>
      addCircles(lng = sel$lon, lat = sel$lat, radius = RAIO_ALERTA_KM * 1000, color = "#b38f00", fill = FALSE, weight = 1.5, dashArray = "6,6") |>
      addCircles(lng = sel$lon, lat = sel$lat, radius = RAIO_CONTINGENCIA_KM * 1000, color = "#F28C1B", fill = FALSE, weight = 2.5) |>
      addCircleMarkers(~lon, ~lat, radius = 11, color = "#ffffff", weight = 2, fillColor = ~cor, fillOpacity = 0.95,
                       label = ~unidade,
                       popup = paste0("<b>", m$unidade, "</b><br>Nível sugerido: ", vapply(m$nivel, nivel_label, "")))
  })

  output$npr_unidades <- renderDT({
    pn <- panorama()
    tab <- data.frame(Concelho = pn$Unidade, `Nível` = vapply(pn$nivel, nivel_label, ""),
                      NPR = ifelse(is.na(pn$npr), "—", pn$npr),
                      Categoria = ifelse(is.na(pn$categoria), "Sem leitura", pn$categoria),
                      Dominante = pn$dominante, Completude = pn$completude,
                      check.names = FALSE, stringsAsFactors = FALSE)
    datatable(tab, rownames = FALSE, options = list(dom = "t", pageLength = 6)) |>
      formatStyle("Categoria", backgroundColor = styleEqual(names(RISCO_COR), unname(RISCO_COR)),
                  color = styleEqual(names(RISCO_TXT), unname(RISCO_TXT)), fontWeight = "bold")
  })

  output$queimadas_table <- renderDT({
    q <- rv$queimadas
    if (is.null(q)) return(datatable(data.frame(Status = "Aguardando dados do NASA FIRMS…"), rownames = FALSE, options = list(dom = "t")))
    datatable(data.frame(Concelho = q$unidade, `Foco mais próximo (km)` = q$foco_mais_proximo_km,
                         `Focos ≤1 km` = q$n_focos_1km, `Focos ≤5 km` = q$n_focos_5km, `Focos ≤10 km` = q$n_focos_10km,
                         `Nível` = unname(LEVEL_LABEL[q$nivel_automatico]), Data = format(q$data_observacao, "%d/%m/%Y"),
                         check.names = FALSE), rownames = FALSE, options = list(dom = "t"))
  })

  output$links_externos <- renderUI({
    req(input$unidade_id)
    u <- CONCELHOS[CONCELHOS$id == input$unidade_id, ]
    div(class = "links-linha nota", tags$b("Camadas complementares: "),
        tags$a(href = sprintf("https://browser.dataspace.copernicus.eu/?zoom=12&lat=%.5f&lng=%.5f", u$lat, u$lon),
               target = "_blank", "🛰️ Copernicus (imagens de satélite) ↗"),
        tags$a(href = "https://atmosphere.copernicus.eu/", target = "_blank", "🌫️ CAMS/Copernicus (qualidade do ar) ↗"),
        tags$a(href = "https://firms.modaps.eosdis.nasa.gov/map/", target = "_blank", "🔥 Mapa NASA FIRMS ↗"))
  })



  ## ------------------------------------------------------------ registro
  output$log_table <- renderDT(datatable(rv$log, rownames = FALSE,
    colnames = c("Data/hora", "Concelho", "Indicador", "Origem", "Nível", "Detalhe"),
    options = list(pageLength = 10, scrollX = TRUE)))

  output$download_csv <- downloadHandler(
    filename = function() paste0("registro-cabo-verde-", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write.csv(rv$log, file, row.names = FALSE, fileEncoding = "UTF-8"))

  observeEvent(input$clear_log, {
    showModal(modalDialog(
      title = "Apagar o registro?",
      "Todo o histórico de leituras e decisões será apagado. Recomenda-se exportar o CSV antes.",
      footer = tagList(modalButton("Cancelar"), actionButton("clear_log_ok", "Apagar", class = "btn-danger"))))
  })
  observeEvent(input$clear_log_ok, { removeModal(); rv$log <- empty_log(); save_log(rv$log) })

  ## ------------------------------------------------------------ boletim
  ## Boletim tecnico em paginas A4 (modelo: boletim climatico com capa,
  ## texto em duas colunas, figuras numeradas com legenda e rodape paginado).
  MESES <- c("janeiro", "fevereiro", "março", "abril", "maio", "junho", "julho",
             "agosto", "setembro", "outubro", "novembro", "dezembro")
  ## Cor por ilha (usada no grafico de pontos do boletim)
  ILHAS <- unique(CONCELHOS$ilha)
  ILHA_COR <- setNames(grDevices::hcl.colors(length(ILHAS), "Dark 3"), ILHAS)
  logo_sds_b64 <- function(altura = 28) {
    f <- file.path("www", LOGO_SDS); if (!file.exists(f)) return(NULL)
    tags$img(src = paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(f, "raw", file.info(f)$size))),
             style = sprintf("height:%dpx;vertical-align:middle;margin-right:6px;", altura))
  }
  logos_b64 <- function(altura = NULL) {
    arqs <- file.path("www", LOGOS_ARQUIVOS)
    arqs <- arqs[file.exists(arqs)]
    lapply(arqs, function(f) tags$img(
      src = paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(f, "raw", file.info(f)$size))),
      style = if (!is.null(altura)) paste0("height:", altura, "px;") else NULL))
  }
  cel_nivel <- function(l) tags$td(class = "niv", style = sprintf("background:%s;color:%s;", nivel_cor(l), nivel_txt(l)), nivel_label(l))
  cel_risco <- function(ct) tags$td(class = "niv", style = sprintf("background:%s;color:%s;", risco_cor(ct), risco_txt(ct)),
                                    if (is.na(ct)) "Sem leitura" else ct)
  chip_nivel <- function(l) tags$span(class = "chip", style = sprintf("background:%s;color:%s;", nivel_cor(l), nivel_txt(l)), nivel_label(l))
  utci_cls <- function(d) if (!is.null(d$utci_sust)) d$utci_sust else d$utci_max
  
  ## ---- pagina A4 com cabecalho, faixa e rodape numerado
  bol_pagina <- function(n, edicao, ...) {
    div(class = "pg",
        div(class = "faixa", tags$i(class = "f1"), tags$i(class = "f2"), tags$i(class = "f3")),
        div(class = "pg-cab",
            div(class = "t", "Boletim de Monitoramento Clima e Saúde · Cabo Verde"),
            div(class = "s", paste0("Eventos climáticos por ilha e concelho · ", edicao))),
        ...,
        div(class = "pg-rod",
            span(logos_b64(22), "Sala de Situação de Saúde"),
            span(paste0("Página | ", n))))
  }
  figura <- function(n, svg, legenda, extra = NULL) {
    div(class = "fig", svg, extra, div(class = "cap", tags$b(paste0("Figura ", n, ". ")), legenda))
  }
  
  ## ---- textos automaticos
  texto_situacao <- function(uid, df) {
    x <- df[df$id == uid, ]; top <- pior_nivel(x$nivel)
    det <- x$eixo[!is.na(x$nivel) & x$nivel %in% top]
    esc <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
    p <- rv$prev[[uid]]; di <- p$prev$diario; hoje <- hoje_cv()
    dh <- if (!is.null(di)) di[di$data == hoje, ] else NULL
    q <- rv$queimadas; qq <- if (!is.null(q)) q[q$id == uid, ] else NULL
    par1 <- paste0("Em ", format(hoje, "%d/%m/%Y"), ", o concelho de ", nome_unidade(uid), " encontra-se no nível operacional ",
                   nivel_label(top),
                   if (length(det) && !identical(top, "rotina")) paste0(", definido por: ", nomes_eventos(det)) else "",
                   ". Dos ", nrow(x), " eventos monitorados, ", length(esc),
                   if (length(esc) == 1) " está" else " estão", " com nível ≥ 1",
                   if (length(esc)) paste0(" (", nomes_eventos(esc), ")") else "", ".")
    par2 <- if (!is.null(dh) && nrow(dh)) {
      nm <- normal_do_mes(p$clima, hoje); dif <- dh$tmax - nm
      paste0("A temperatura máxima prevista para hoje é de ", fmt_val(dh$tmax, 1, " °C"),
             if (is.finite(dif)) paste0(", ", fmt_val(abs(dif), 1, " °C"), if (dif >= 0) " acima" else " abaixo",
                                        " da normal climatológica de ", MESES[as.integer(format(hoje, "%m"))],
                                        " (", fmt_val(nm, 1, " °C"), "; ERA5, 1991–2020)") else "",
             ". O UTCI mantido por pelo menos ", UTCI_HORAS_MIN, " h deve atingir ", fmt_val(utci_cls(dh), 0, " °C"),
             ", o que corresponde a ", categoria_utci(utci_cls(dh)), ". A umidade relativa mínima prevista é de ",
             fmt_val(dh$ur_min, 0, "%"),
             { p10 <- p10_ur_do_dia(p$clima, hoje)   ## P10 local da UR minima (so referencia)
             if (isTRUE(dh$ur_min < p10)) paste0(", abaixo do P10 local para a época (", fmt_val(p10, 0, "%"), "; só referência)") else "" },
             ". Há previsão de ", fmt_val(dh$chuva_dia, 0, " mm"), " de chuva (probabilidade de ",
             fmt_val(dh$prob, 0, "%"), ") e rajadas de até ", fmt_val(dh$rajada_max, 0, " km/h"), ".")
    } else "A previsão meteorológica do concelho não estava disponível no momento da emissão."
    ar <- linha(df, uid, "ar")
    par3 <- paste0(
      if (!is.null(qq) && nrow(qq) == 1 && is.na(qq$foco_mais_proximo_km)) "Nas últimas 24 horas, o NASA FIRMS não detectou focos de calor no arquipélago. "
      else if (!is.null(qq) && nrow(qq) == 1) paste0(
        "Nas últimas 24 horas, o foco de calor mais próximo detectado pelo NASA FIRMS está a ",
        fmt_val(qq$foco_mais_proximo_km, 1, " km"), " da sede do concelho, com ", qq$n_focos_10km,
        if (qq$n_focos_10km == 1) " foco" else " focos", " em um raio de 10 km. ")
      else "Os dados de focos de calor do NASA FIRMS não estavam disponíveis no momento da emissão. ",
      "Quanto à qualidade do ar, a leitura indica o nível ", nivel_label(ar$nivel), " (", ar$resumo, ").")
    tagList(tags$p(par1), tags$p(par2), tags$p(par3))
  }
  
  texto_prognostico <- function(uid) {
    p <- rv$prev[[uid]]; di <- p$prev$diario; hoje <- hoje_cv()
    if (is.null(di)) return(tags$p("Prognóstico indisponível no momento da emissão."))
    d <- di[di$data > hoje & di$data <= hoje + 6, ]
    if (!nrow(d)) return(tags$p("Prognóstico indisponível no momento da emissão."))
    iq <- which.max(d$tmax); n_ur <- sum(d$ur_min < p10_ur_do_dia(p$clima, d$data), na.rm = TRUE)   ## dias abaixo do P10 local
    n_utci <- sum(utci_cls(d) > 32, na.rm = TRUE)
    p90 <- p90_do_dia(p$clima, d$data, "p90_tmax"); n_quente <- sum(d$tmax > p90, na.rm = TRUE)
    chuva <- sum(d$chuva_dia, na.rm = TRUE); ic <- which.max(d$chuva_dia)
    tagList(
      tags$p(paste0("Para os próximos seis dias, a temperatura máxima deve variar entre ", fmt_val(min(d$tmax, na.rm = TRUE), 0, " °C"),
                    " e ", fmt_val(max(d$tmax, na.rm = TRUE), 0, " °C"), ", com o dia mais quente previsto para ",
                    fmt_dia(d$data[iq]), ". ",
                    if (n_quente) paste0("Em ", n_quente, if (n_quente == 1) " dia" else " dias",
                                         " a máxima prevista fica acima do P90 local (percentil 90 do concelho para a época); 3 ou mais dias seguidos caracterizam onda de calor. ")
                    else "Não há previsão de máximas acima do P90 local. ",
                    if (n_utci) paste0("O UTCI sustentado deve superar 32 °C (estresse térmico forte) em ", n_utci,
                                       if (n_utci == 1) " dia." else " dias.") else "")),
      tags$p(paste0("A umidade relativa mínima deve ficar entre ", fmt_val(min(d$ur_min, na.rm = TRUE), 0, "%"), " e ",
                    fmt_val(max(d$ur_min, na.rm = TRUE), 0, "%"),
                    if (n_ur) paste0(", com ", n_ur, if (n_ur == 1) " dia" else " dias", " abaixo do P10 local para a época (só referência)") else "",
                    ". O acumulado de chuva previsto no período é de ", fmt_val(chuva, 0, " mm"),
                    if (isTRUE(d$chuva_dia[ic] >= 1)) paste0(", com maior volume em ", fmt_dia(d$data[ic]),
                                                             " (", fmt_val(d$chuva_dia[ic], 0, " mm"), ")") else "", "."))
    )
  }
  
  ORIENTACOES <- list(
    calor = c("Garantir acesso a água potável e reforçar a hidratação.",
              "Evitar atividades físicas e de campo ao ar livre entre 10h e 16h.",
              "Atenção a idosos, gestantes, crianças e pessoas com doenças crônicas.",
              "Procurar atendimento em caso de tontura, náusea, câimbras ou confusão mental (emergência médica: 130)."),
    umidade = c("Beber bastante água ao longo do dia.",
                "Evitar exercícios ao ar livre entre 11h e 15h.",
                "Umidificar ambientes (recipientes com água, toalhas úmidas).",
                "Usar soro fisiológico para olhos e narinas."),
    incendio = c("Não realizar queimas de qualquer natureza.",
                 "Comunicar fogo ou fumaça aos Bombeiros (131).",
                 "Manter rotas de saída desobstruídas próximas a áreas vegetadas."),
    ar = c("Reduzir atividades físicas ao ar livre, sobretudo para pessoas com asma, DPOC ou doenças cardiovasculares.",
           "Manter janelas fechadas nos períodos de poeira ou bruma seca."),
    chuva = c("Não se abrigar debaixo de árvores ou próximo a torres e postes.",
              "Evitar áreas com histórico de alagamento.",
              "Retirar aparelhos elétricos da tomada durante descargas elétricas.",
              "Em emergência: Bombeiros (131), emergência médica (130) e Polícia Nacional (132)."),
    sargaco = ORIENTACOES_SARGACO
  )
  
  bloco_orientacoes <- function(uid, df) {
    x <- df[df$id == uid, ]
    ativos <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
    ## encalhe de sargaco registrado (informativo) tambem traz as orientacoes
    if (any(x$eixo == "sargaco" & grepl("^Encalhe", x$resumo))) ativos <- unique(c(ativos, "sargaco"))
    if (!length(ativos)) return(div(class = "acoes", tags$p("Todos os eventos no nível 0 (rotina): manter o monitoramento de rotina.")))
    div(class = "acoes", lapply(ativos, function(a) {
      itens <- ORIENTACOES[[a]]
      
      la <- linha(df, uid, a)$nivel
      tagList(tags$h4(AXES[[a]]$icone, " ", AXES[[a]]$evento, " — ", if (valido_nivel(la)) nivel_label(la) else "encalhe registrado"),
              tags$ul(lapply(itens, tags$li)))
    }))
  }
  
  ## ---- figuras
  fig_temp_unidade <- function(uid, n) {
    p <- rv$prev[[uid]]; di <- p$prev$diario; hoje <- hoje_cv()
    if (is.null(di)) return(NULL)
    d <- di[di$data >= hoje - 3 & di$data <= hoje + 6, ]; x <- as.numeric(d$data)
    lim <- p90_do_dia(p$clima, d$data, "p90_tmax")
    figura(n, svg_painel(x, list(list(y = d$tmax, cor = "#c00000", lwd = 3.5, pontos = TRUE),
                                 list(y = d$tmin, cor = "#1F6FA3", lwd = 3, pontos = TRUE),
                                 list(y = lim, cor = "#7a2500", lwd = 2.5, tracejado = TRUE),
                                 list(y = utci_cls(d), cor = "#351c75", lwd = 3, pontos = TRUE)),
                         xticks = x, xlabs = format(d$data, "%d/%m"), ylab = "°C",
                         vline = list(x = as.numeric(hoje), rot = "hoje"),
                         legenda = list(list(rot = "Tmáx", cor = "#c00000"), list(rot = "Tmín", cor = "#1F6FA3"),
                                        list(rot = "P90 local", cor = "#7a2500", tracejado = TRUE),
                                        list(rot = paste0("UTCI ", UTCI_HORAS_MIN, " h"), cor = "#351c75")), h = 250),
           paste0("Temperaturas máxima e mínima, limiar de onda de calor (P90 local da Tmáx para a época, 1991–2020) e UTCI sustentado em ",
                  nome_unidade(uid), ": 3 dias anteriores e previsão de 6 dias. Dados: Open-Meteo e ERA5 (1991–2020)."))
  }
  
  fig_ur_unidade <- function(uid, n) {
    p <- rv$prev[[uid]]; di <- p$prev$diario; hoje <- hoje_cv()
    if (is.null(di)) return(NULL)
    d <- di[di$data >= hoje - 3 & di$data <= hoje + 6, ]; x <- as.numeric(d$data)
    p10 <- p10_ur_do_dia(p$clima, d$data)   ## P10 local da UR minima para cada dia (ERA5 1991-2020)
    figura(n, svg_painel(x, list(list(y = d$ur_min, cor = "#1F6FA3", lwd = 3.5, pontos = TRUE),
                                 list(y = p10, cor = "#e08a00", lwd = 2.5, tracejado = TRUE)), ylim = c(0, 100),
                         xticks = x, xlabs = format(d$data, "%d/%m"), ylab = "UR mín. %",
                         vline = list(x = as.numeric(hoje), rot = "hoje"),
                         legenda = list(list(rot = "UR mínima", cor = "#1F6FA3"),
                                        list(rot = "P10 local", cor = "#e08a00", tracejado = TRUE)), h = 210),
           paste0("Umidade relativa mínima diária em ", nome_unidade(uid),
                  " e P10 local da UR mínima para a época (ERA5, 1991–2020), só como referência: não há limiar de baixa umidade validado para Cabo Verde. Dados: Open-Meteo e ERA5."))
  }
  
  ## Comparativo entre concelhos: um ponto por concelho, agrupado por ilha.
  ## Segmento = menor e maior valor dos proximos 7 dias; ponto = valor mais critico da semana.
  fig_comparativa <- function(var, n, legenda_txt, extremo = c("max", "min"), unidade = "", casas = 0,
                              xlab = "", ref = NULL) {
    extremo <- match.arg(extremo)
    hoje <- hoje_cv(); datas <- hoje + 0:6
    d <- do.call(rbind, lapply(seq_len(nrow(CONCELHOS)), function(i) {
      di <- rv$prev[[CONCELHOS$id[i]]]$prev$diario
      y <- if (is.null(di)) rep(NA_real_, 7) else di[[var]][match(datas, di$data)]
      ext <- if (extremo == "max") max_ok(y) else min_ok(y)
      data.frame(rotulo = CONCELHOS$unidade[i], ilha = CONCELHOS$ilha[i], lo = min_ok(y), hi = max_ok(y),
                 ponto = ext, texto = if (is.finite(ext)) fmt_val(ext, casas, unidade) else "sem dado",
                 stringsAsFactors = FALSE)
    }))
    leg <- div(class = "leg-u", lapply(names(ILHA_COR), function(il)
      span(tags$i(style = sprintf("background:%s;", ILHA_COR[[il]])), il)))
    figura(n, svg_pontos_ilha(d, ILHA_COR, xlab = xlab, ref = ref), legenda_txt, extra = leg)
  }

  ## ---- documento completo
  boletim_doc <- function(sel, obs, edicao_txt = "") {
    df <- estado()
    uids <- if (identical(sel, "todas")) CONCELHOS$id else sel
    hoje <- hoje_cv()
    edicao <- paste0(if (nzchar(trimws(edicao_txt %||% ""))) paste0("Nº ", trimws(edicao_txt), " · ") else "",
                     format(hoje, "%d/%m/%Y"))
    emitido <- format(Sys.time(), "%d/%m/%Y, %H:%M", tz = TZ_CV)
    pg <- 0; nf <- 0
    prox_pg <- function() { pg <<- pg + 1; pg }
    prox_fig <- function() { nf <<- nf + 1; nf }
    
    ## Capa
    capa <- div(class = "pg capa",
                div(class = "capa-circ c1"), div(class = "capa-circ c2"), div(class = "capa-circ c3"),
                div(class = "capa-in",
                    div(class = "capa-logos", logos_b64(46)),
                    div(class = "capa-tag", "Sala de Situação de Saúde · Cabo Verde"),
                    div(class = "capa-tit", "Boletim de", tags$br(), "Monitoramento", tags$br(), "Climático"),
                    div(class = "capa-sub", "Clima e saúde em Cabo Verde · ilhas e concelhos"),
                    div(class = "capa-box",
                        if (length(uids) > 1) "Todos os concelhos monitorados" else nome_unidade(uids), tags$br(),
                        tags$span(style = "font-weight:400;font-size:14px;",
                                  paste0("Situação em ", format(hoje, "%d"), " de ", MESES[as.integer(format(hoje, "%m"))],
                                         " de ", format(hoje, "%Y"), " · emitido em ", emitido))),
                    div(class = "capa-num", edicao),
                    div(class = "capa-rod", "Sala de Situação de Saúde")),
                div(class = "capa-barra", style = "position:absolute;left:0;right:0;bottom:0;",
                    tags$i(class = "f1"), tags$i(class = "f2"), tags$i(class = "f3")))
    
    ## Resumo executivo
    esc_tot <- vapply(uids, function(uid) { x <- df[df$id == uid, ]; pior_nivel(x$nivel) }, "")
    esc_tot[is.na(esc_tot)] <- "sem_leitura"
    resumo_pg <- bol_pagina(prox_pg(), edicao,
                            tags$h2("Resumo executivo"),
                            div(class = "cols2",
                                tags$p(paste0("Este boletim consolida, para ", if (length(uids) > 1) paste0(length(uids), " concelhos de Cabo Verde") else nome_unidade(uids),
                                              ", a classificação automática de eventos climáticos com potencial impacto à saúde: calor extremo, ",
                                              "focos de calor, qualidade do ar e tempestades, além de baixa umidade e sargaço (só informativos). ",
                                              "Os níveis (0 a 3) são sugeridos pelo painel com limiares provisórios, a validar com o INMG e as ",
                                              "autoridades de saúde de Cabo Verde; a decisão operacional é da Sala de Situação.")),
                                tags$p(paste0("Na data de referência, ",
                                              paste(vapply(unique(esc_tot), function(l) {
                                                n <- sum(esc_tot == l); paste0(n, if (n == 1) " concelho está" else " concelhos estão", " em ", nivel_label(l))
                                              }, ""), collapse = "; "), ".")),
                                tags$p("As seções seguintes apresentam, por concelho, a situação atual, o prognóstico para os próximos dias, ",
                                       "os focos de calor, a matriz de risco e orientações à população.")),
                            tags$h3("Situação por concelho"),
                            tags$table(class = "tab",
                                       tags$tr(tags$th("Concelho"), tags$th("Nível sugerido"), tags$th("Eventos com nível ≥ 1"), tags$th("NPR")),
                                       lapply(uids, function(uid) {
                                         x <- df[df$id == uid, ]; top <- pior_nivel(x$nivel)
                                         esc <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
                                         r <- resumo_npr(calcular_risco(niveis_unidade(df, uid)))
                                         tags$tr(tags$td(tags$b(nome_unidade(uid))), cel_nivel(top),
                                                 tags$td(if (length(esc)) nomes_eventos(esc) else "—"),
                                                 tags$td(if (is.na(r$npr)) "sem leitura" else paste0(r$npr, " · ", r$categoria)))
                                       })),
                            if (length(uids) > 1) tagList(
                              fig_comparativa("tmax", prox_fig(),
                                              "Temperatura máxima prevista por concelho nos próximos 7 dias, agrupada por ilha. Ponto = maior valor da semana; segmento = variação entre o menor e o maior valor. Dados: Open-Meteo.",
                                              extremo = "max", unidade = " °C", casas = 1, xlab = "Tmáx (°C)"),
                              fig_comparativa("ur_min", prox_fig(),
                                              "Umidade relativa mínima prevista por concelho nos próximos 7 dias, agrupada por ilha. Ponto = menor valor da semana; segmento = variação do período. Sem linha de referência: não há limiar de baixa umidade validado para Cabo Verde, e o P10 local muda de concelho para concelho. Dados: Open-Meteo.",
                                              extremo = "min", unidade = "%", casas = 0, xlab = "UR mínima (%)")
                            ))
    
    ## Paginas por unidade (2 por unidade)
    paginas_unid <- lapply(uids, function(uid) {
      q <- rv$queimadas; qq <- if (!is.null(q)) q[q$id == uid, ] else NULL
      rdf <- calcular_risco(niveis_unidade(df, uid)); r <- resumo_npr(rdf)
      di <- rv$prev[[uid]]$prev$diario; hoje <- hoje_cv()
      fut <- if (!is.null(di)) di[di$data >= hoje & di$data <= hoje + 6, ] else NULL
      top <- pior_nivel(df$nivel[df$id == uid])
      tagList(
        bol_pagina(prox_pg(), edicao,
                   tags$h2(nome_unidade(uid), " ", chip_nivel(top)),
                   tags$h5("Situação atual"),
                   div(class = "cols2", texto_situacao(uid, df)),
                   tags$h5("Eventos monitorados"),
                   tags$table(class = "tab",
                              tags$tr(tags$th("Evento"), tags$th("Nível"), tags$th("Indicador-chave"), tags$th("Base da classificação")),
                              lapply(AXIS_IDS, function(aid) {
                                xa <- linha(df, uid, aid)
                                tags$tr(tags$td(tags$b(AXES[[aid]]$evento)),
                                        if (aid %in% EVENTOS_INFO && !valido_nivel(xa$nivel))
                                          tags$td(class = "niv", style = "background:#475569;color:#ffffff;", "Informativo")
                                        else cel_nivel(xa$nivel), tags$td(xa$resumo),
                                        tags$td(class = "b-det", lapply(strsplit(xa$detalhe, " || ", fixed = TRUE)[[1]], div),
                                                if (xa$modo %in% LEVELS) div(tags$b("Nível definido manualmente pela Sala de Situação."))))
                              })),
                   fig_temp_unidade(uid, prox_fig())),
        bol_pagina(prox_pg(), edicao,
                   tags$h2(nome_unidade(uid), " — prognóstico e risco"),
                   tags$h5("Prognóstico para os próximos dias"),
                   div(class = "prog", texto_prognostico(uid)),
                   if (!is.null(fut) && nrow(fut)) {
                     w <- vento_criterio(fut)
                     tags$table(class = "tab",
                                tags$tr(tags$th("Dia"), tags$th("Mín. / Máx."), tags$th("UR mín."), tags$th(paste0("UTCI ", UTCI_HORAS_MIN, " h")),
                                        tags$th("Chuva"), tags$th("Vento")),
                                lapply(seq_len(nrow(fut)), function(k) tags$tr(
                                  tags$td(if (fut$data[k] == hoje) "Hoje" else fmt_dia(fut$data[k])),
                                  tags$td(paste0(fmt_val(fut$tmin[k], 0, "°"), " / ", fmt_val(fut$tmax[k], 0, "°"))),
                                  tags$td(fmt_val(fut$ur_min[k], 0, "%")), tags$td(fmt_val(utci_cls(fut)[k], 0, "°")),
                                  tags$td(paste0(fmt_val(fut$chuva_dia[k], 0, " mm"), " (", fmt_val(fut$prob[k], 0, "%"), ")")),
                                  tags$td(fmt_val(w[k], 0, " km/h")))))
                   },
                   fig_ur_unidade(uid, prox_fig()),
                   tags$h5("Focos de calor e matriz de risco"),
                   tags$p(if (!is.null(qq) && nrow(qq) == 1 && is.na(qq$foco_mais_proximo_km)) "Focos de calor (NASA FIRMS, últimas 24 h): nenhum foco no arquipélago."
                   else if (!is.null(qq) && nrow(qq) == 1) paste0(
                     "Focos de calor (NASA FIRMS, últimas 24 h): mais próximo a ", fmt_val(qq$foco_mais_proximo_km, 1, " km"),
                     "; em até 1, 5 e 10 km: ", qq$n_focos_1km, ", ", qq$n_focos_5km, " e ", qq$n_focos_10km, ".")
                     else "Sem dado do NASA FIRMS no momento da emissão."),
                   tags$table(class = "tab",
                              tags$tr(tags$th("Evento"), tags$th("P"), tags$th("I"), tags$th("NR = P × I"), tags$th("Categoria")),
                              lapply(seq_len(nrow(rdf)), function(k) tags$tr(
                                tags$td(rdf$evento[k]), tags$td(ifelse(is.na(rdf$P[k]), "—", rdf$P[k])), tags$td(rdf$I[k]),
                                tags$td(ifelse(is.na(rdf$NR[k]), "—", rdf$NR[k])), cel_risco(rdf$categoria[k])))),
                   tags$p(tags$b("NPR: "), if (is.na(r$npr)) "sem leitura" else paste0(r$npr, " — ", r$categoria),
                          paste0(" · evento dominante: ", if (length(r$dominantes)) paste(r$dominantes, collapse = ", ") else "—",
                                 " · completude: ", r$n_validos, " de ", r$n_total, ".")),
                   tags$h5("Orientações à população"),
                   bloco_orientacoes(uid, df))
      )
    })
    
    ## Pagina final: observacoes, notas metodologicas e expediente
    final_pg <- bol_pagina(prox_pg(), edicao,
                           if (nzchar(trimws(obs %||% ""))) tagList(tags$h2("Observações da Sala de Situação"), div(class = "b-obs", obs)),
                           tags$h2("Notas metodológicas"),
                           div(class = "cols2",
                               tags$p("Cada evento recebe um nível de 0 a 3, sugerido pelo painel a partir dos dados climáticos com limiares provisórios, ",
                                      "a validar com o INMG e as autoridades de saúde de Cabo Verde; quando há mais de uma fonte, prevalece a de maior gravidade. ",
                                      "O nível do concelho é o maior entre os eventos; a decisão operacional é da Sala de Situação. ",
                                      "A ausência de dado é registrada como “sem leitura” e não equivale ao nível 0."),
                               tags$p("O Nível de Risco é NR = P × I (matriz 4 × 4), em que P é a possibilidade associada ao nível (1 a 4) e I o impacto ",
                                      "de referência do evento (1 a 4; valores provisórios). O NPR corresponde ao maior NR entre os eventos com leitura válida."),
                               tags$p(paste0("Critérios operacionais: o UTCI e o índice de calor (só informativos) não definem o nível; o UTCI é calculado com o valor mantido por pelo menos ", UTCI_HORAS_MIN, " h no dia; a tempestade ",
                                             "é classificada só pela chuva diária (≥ 20 mm Alerta; ≥ 50 mm Emergência; ETCCDI e CCKP), e o vento aparece só como informação; focos de calor das últimas 24 h, sem duplicatas.")),
                               tags$p("A climatologia usa uma única reanálise (ERA5, 1991–2020, janela de 5 dias). A previsão é comparada ao P90 local ",
                                      "corrigido pelo viés previsão × ERA5 no mesmo ponto. A reanálise tende a subestimar a Tmáx junto à costa; ",
                                      "por isso a classificação é por percentil local, e os valores absolutos de Tmáx citados podem ficar abaixo do medido nas estações do INMG.")),
                           tags$table(class = "exp",
                                      tags$tr(tags$td("Avisos"), tags$td("INMG — avisos oficiais ainda não integrados (sem API pública).")),
                                      tags$tr(tags$td("Previsão"), tags$td("Open-Meteo (modelos numéricos) na coordenada de cada concelho.")),
                                      tags$tr(tags$td("Climatologia"), tags$td("ERA5/ECMWF (fonte única), 1991–2020, janela de 5 dias: P90/P95 sazonais de Tmáx e Tmín e P10 da UR mínima por concelho, normal mensal de Tmáx, T95 e EHF85.")),
                                      tags$tr(tags$td("Calor"), tags$td("Onda de calor pelo WSDI (cliMAPAS-CV, INGT, 2025); Excess Heat Factor (Nairn e Fawcett, 2015), UTCI (Bröde et al., 2012) e índice de calor (NWS; Rothfusz, 1990) apenas informativos; peso do calor noturno pelo estudo multicêntrico MCC sobre noites quentes (Environ Int, 2025).")),
                                      tags$tr(tags$td("Focos de calor"), tags$td("NASA FIRMS — satélites VIIRS (S-NPP, NOAA-20 e NOAA-21), últimas 24 h.")),
                                      tags$tr(tags$td("Qualidade do ar"), tags$td("CAMS/Copernicus (modelo, via Open-Meteo): média de 24 h de MP10 e MP2,5, com poeira do Saara; limiares pelas Diretrizes de Qualidade do Ar da OMS (2021). Sem medição de superfície integrada.")),
                                      tags$tr(tags$td("Sargaço"), tags$td("Registro de encalhes da Sala de Situação; índice de algas flutuantes por satélite do Copernicus Marine Service (só informativo)."))),
                           tags$h3("Legenda dos níveis operacionais"),
                           div(lapply(LEVELS, chip_nivel)),
                           tags$h2("Expediente"),
                           tags$table(class = "exp",
                                      tags$tr(tags$td("Elaboração"), tags$td(logo_sds_b64(28), " Sala de Situação de Saúde — Faculdade de Ciências da Saúde")),
                                      tags$tr(tags$td("Emissão"), tags$td(emitido))),
                           tags$p(class = "b-det", style = "margin-top:14px;",
                                  "Documento de apoio à decisão gerado automaticamente a partir do painel de monitoramento. Não substitui os avisos oficiais ",
                                  "do INMG, da Proteção Civil ou das autoridades de saúde de Cabo Verde."))
    div(class = "boletim", capa, resumo_pg, paginas_unid, final_pg)
  }
  
  obs_bol <- debounce(reactive(input$bol_obs), 800)
  output$bol_previa <- renderUI(boletim_doc(input$bol_unid, obs_bol(), input$bol_num))
  
  output$bol_download <- downloadHandler(
    filename = function() paste0("boletim_cabo_verde_",
                                 if (identical(input$bol_unid, "todas")) "todos_concelhos" else input$bol_unid,
                                 "_", format(Sys.time(), "%Y%m%d_%H%M"), ".html"),
    content = function(file) {
      corpo <- as.character(boletim_doc(input$bol_unid, input$bol_obs, input$bol_num))
      html <- paste0('<!DOCTYPE html><html lang="pt"><head><meta charset="utf-8">',
                     '<title>Boletim de Monitoramento Clima e Saúde — Cabo Verde</title>',
                     '<style>body{margin:0;padding:16px 0;background:#E9EDF1;}', css_boletim, '</style></head><body>',
                     corpo, '</body></html>')
      writeLines(enc2utf8(html), file, useBytes = TRUE)
    }
  )

  ## ============================================================ VISAO NACIONAL (TV)
  ## Clicar num concelho (lista, linha da tabela ou mapa) abre a aba Concelho
  abrir_concelho <- function(uid) {
    if (is.null(uid) || !uid %in% CONCELHOS$id) return()
    updateSelectInput(session, "unidade_id", selected = uid)
    nav_select("principal", "concelho", session = session)
  }
  observeEvent(input$ir_concelho, abrir_concelho(input$ir_concelho))
  observeEvent(input$mapa_nacional_marker_click, abrir_concelho(input$mapa_nacional_marker_click$id))
  ao_clicar <- function(uid) sprintf("Shiny.setInputValue('ir_concelho', '%s', {priority: 'event'})", uid)

  clim_status <- reactive({ rv$prev_em; status_climatologia() })
  vuln_classe <- function(uid) if (isTRUE(VULN$ok)) VULN$tab$classe[match(uid, VULN$tab$id)] else NA_character_
  encalhes_recentes <- function(dias = 7) {
    r <- rv$sarg
    if (is.null(r) || !nrow(r)) return(r)
    d <- data_iso(r$data_observacao)
    r[is.finite(d) & d >= hoje_cv() - dias, , drop = FALSE]
  }
  nivel_concelho <- function(df, uid) pior_nivel(df$nivel[df$id == uid])

  output$tv_hora <- renderUI(paste0("Previsão atualizada às ", format(rv$prev_em %||% Sys.time(), "%H:%M", tz = TZ_CV),
                                    " · ", format(hoje_cv(), "%d/%m/%Y")))

  output$tv_clock <- renderText({ invalidateLater(30000, session); format(Sys.time(), "%d/%m/%Y %H:%M", tz = TZ_CV) })

  output$tv_topo <- renderUI({
    df <- estado(); pn <- panorama()
    kpi_nivel <- function(l) {
      n <- sum(pn$nivel %in% l)
      div(class = "tv-kpi", style = sprintf("background:%s;color:%s;border-color:%s;", LEVEL_COLOR[[l]], LEVEL_TXT[[l]], LEVEL_COLOR[[l]]),
          div(class = "k-n", n), div(class = "k-l", LEVEL_LABEL[[l]], " · ", if (n == 1) "concelho" else "concelhos"))
    }
    ativos <- pn$id[pn$nivel %in% NIVEIS_ATIVOS]
    ilhas_at <- unique(CONCELHOS$ilha[match(ativos, CONCELHOS$id)])
    ev_txt <- lapply(AXIS_RISCO, function(a) {
      n_ev <- sum(df$eixo == a & df$nivel %in% NIVEIS_ATIVOS)
      tags$span(class = paste("tv-ev-pill", if (n_ev > 0) "ativo" else ""), AXES[[a]]$icone, AXES[[a]]$curto, tags$b(n_ev))
    })
    div(class = "tv-topo",
        lapply(LEVELS, kpi_nivel),
        div(class = "tv-kpi",
            div(class = "k-l", style = "color:#64748B;margin-top:0;", "ILHAS COM NÍVEL ≥ 1"),
            div(class = "k-n", style = "color:#003366;", length(ilhas_at), tags$span(style = "font-size:.5em;color:#94A3B8;", " / 9")),
            div(class = "k-s", if (length(ilhas_at)) paste(ilhas_at, collapse = ", ") else "Nenhuma ilha em alerta")),
        div(class = "tv-kpi",
            div(class = "k-l", style = "color:#64748B;margin-top:0;", "CONCELHOS COM NÍVEL ≥ 1, POR EVENTO"),
            div(class = "k-s", ev_txt)))
  })

  output$mapa_nacional <- renderLeaflet({
    df <- estado()
    m <- as.data.frame(CONCELHOS)
    m$nivel <- vapply(m$id, function(uid) nivel_concelho(df, uid), "")
    m$cor <- vapply(m$nivel, nivel_cor, "")
    m$rot <- vapply(m$nivel, nivel_label, "")
    leaflet(m, options = leafletOptions(zoomSnap = 0.25)) |>
      addTiles() |>
      fitBounds(-25.4, 14.8, -22.65, 17.25) |>
      addCircleMarkers(~lon, ~lat, layerId = ~id, radius = 11, color = "#ffffff", weight = 2,
                       fillColor = ~cor, fillOpacity = 0.95, label = ~paste0(unidade, " — ", rot)) |>
      addLegend("bottomleft", colors = unname(LEVEL_COLOR), labels = unname(LEVEL_LABEL), opacity = 1)
  })

  ## Cores de contorno/texto para selos vazados sobre fundo branco
  TV_NIVEL_BORDA <- c(rotina = "#2E7D32", alerta = "#CA8A04", contingencia = "#EA580C", calamidade = "#C00000")
  TV_VULN_BORDA  <- c("Muito baixa" = "#64748B", "Baixa" = "#7E57C2", "Média" = "#6D28D9", "Alta" = "#5B21B6", "Muito alta" = "#311B92")
  VULN_ABREV     <- c("Muito baixa" = "M. baixa", "Baixa" = "Baixa", "Média" = "Média", "Alta" = "Alta", "Muito alta" = "M. alta")
  tv_cor_borda   <- function(l) if (valido_nivel(l)) TV_NIVEL_BORDA[[l]] else SEM_DADO

  TV_COLUNAS <- list(c("Santo Antão", "São Vicente", "São Nicolau"), c("Santiago"), c("Sal", "Boa Vista", "Maio", "Fogo", "Brava"))

  output$tv_ilhas <- renderUI({
    df <- estado()
    bloco_ilha <- function(il) {
      ids <- CONCELHOS$id[CONCELHOS$ilha == il]
      tops <- vapply(ids, function(uid) nivel_concelho(df, uid), "")
      n_conc <- length(ids)
      div(class = "tv-ilha", style = sprintf("flex:%d 1 0;", n_conc + 1),
          div(class = "tv-ilha-t",
              tags$span(il),
              tags$span(class = "tv-ilha-qtd", if (n_conc == 1) "1 conc." else paste(n_conc, "conc."))),
          div(class = "tv-ilha-body",
              lapply(seq_along(ids), function(k) {
                uid <- ids[k]; top <- tops[[k]]
                x <- df[df$id == uid, ]
                ativos <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
                enc <- any(x$eixo == "sargaco" & grepl("^Encalhe", x$resumo))
                ic <- paste(vapply(unique(c(ativos, if (enc) "sargaco")), function(a) AXES[[a]]$icone, ""), collapse = "")
                vc <- vuln_classe(uid)
                cor_n <- tv_cor_borda(top)
                div(class = "tv-row", onclick = ao_clicar(uid),
                    title = paste0(nome_unidade(uid), " — ", nivel_label(top),
                                   if (!is.na(vc)) paste0(" · Vulnerabilidade: ", vc) else "",   ## so aparece ao passar o mouse
                                   if (length(ativos)) paste0(" (", nomes_eventos(ativos), ")") else ""),
                    tags$span(class = "tv-nome", nome_curto(uid)),
                    if (nzchar(ic)) tags$span(class = "tv-ic", ic),
                    tags$span(class = "tv-num",
                              style = sprintf("background:%s;border-color:%s;color:%s;", nivel_cor(top), nivel_cor(top), nivel_txt(top)),
                              if (valido_nivel(top)) LEVEL_NUM[[top]] else "—"))
              })))
    }
    tagList(lapply(TV_COLUNAS, function(col) div(class = "tv-col", lapply(col, bloco_ilha))))
  })

  ## Alertas prioritarios: cards brancos com faixa lateral e selos vazados
  output$tv_prioritarios <- renderUI({
    df <- estado(); pn <- panorama()
    at <- pn[pn$nivel %in% NIVEIS_ATIVOS, , drop = FALSE]
    ## leituras que ainda faltam (eventos que entram no risco): enquanto faltar, nao afirma "tudo no Nivel 0"
    n_sem <- sum(df$eixo %in% AXIS_RISCO & is.na(df$nivel))
    if (!nrow(at) && n_sem > 0) {
      return(div(class = "tv-ok-box", style = "color:#475569;border-color:#94A3B8;",
                 div(style = "font-size:2.2rem;line-height:1;", "⏳"),
                 div(style = "font-weight:800;margin-top:6px;", "Carregando dados…"),
                 div(style = "font-size:.85rem;margin-top:4px;",
                     n_sem, if (n_sem == 1) " leitura ainda pendente." else " leituras ainda pendentes.",
                     " Se continuar assim por alguns minutos, veja o rodapé.")))
    }
    if (!nrow(at)) {
      return(div(class = "tv-ok-box",
                 div(style = "font-size:2.2rem;line-height:1;", "✓"),
                 div(style = "font-weight:800;margin-top:6px;", "Todos os concelhos no Nível 0"),
                 div(style = "font-size:.85rem;margin-top:4px;", "Monitorização de rotina em todo o arquipélago.")))
    }
    ## ordem: maior nivel, depois maior risco (NPR); empate pelo nome do concelho
    at <- at[order(-unname(LEVEL_NUM[at$nivel]), -ifelse(is.na(at$npr), 0, at$npr), nome_curto(at$id)), , drop = FALSE]
    top5 <- head(at, 5)
    resto <- nrow(at) - nrow(top5)
    tagList(
      lapply(seq_len(nrow(top5)), function(i) {
        uid <- top5$id[i]; niv <- top5$nivel[i]
        x <- df[df$id == uid, ]
        evs <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
        ev_str <- paste(vapply(evs, function(a) paste(AXES[[a]]$icone, AXES[[a]]$curto), ""), collapse = " · ")
        vc <- vuln_classe(uid)
        sd <- saude[saude$id == uid, ]
        cor_n <- tv_cor_borda(niv)
        div(class = "tv-prio-card", onclick = ao_clicar(uid), style = sprintf("border-left-color:%s;", cor_n),
            div(class = "tv-prio-top",
                div(class = "tv-prio-nome", nome_curto(uid)),
                tags$span(class = "tv-mini-out", style = sprintf("background:%s;border-color:%s;color:%s;", nivel_cor(niv), nivel_cor(niv), nivel_txt(niv)), nivel_label(niv))),
            div(class = "tv-prio-ev", ev_str),
            div(class = "tv-prio-meta",
                tags$span("Risco ", tags$b(if (is.na(top5$npr[i])) "—" else paste0(top5$npr[i], " · ", top5$categoria[i]))),
                
                if (nrow(sd)) tags$span("65+: ", tags$b(fmt_val(sd$pct_65, 1, "%")))))
      }),
      if (resto > 0) div(class = "tv-prio-mais", paste0("+ ", resto, if (resto == 1) " concelho" else " concelhos", " com nível ≥ 1 (ver lista ao lado)")))
  })

  ## Barra inferior: sargaco e situacao das fontes
  output$tv_rodape <- renderUI({
    pn <- panorama()
    enc <- encalhes_recentes(7)
    n_enc <- if (is.null(enc)) 0 else nrow(enc)
    cs <- clim_status()
    firms_ok <- is.null(rv$queimadas_erro) && !is.null(rv$queimadas)
    calor_sem <- sum(estado()$eixo == "calor" & is.na(estado()$nivel))
    div(class = "tv-rodape",
        elaboracao_ui(26),
        div("🌿 Sargaço (7 dias): ", tags$b(n_enc, if (n_enc == 1) " encalhe registrado" else " encalhes registrados"),
            if (!is.null(rv$sarg_data)) paste0(" · satélite: semana até ", format(rv$sarg_data, "%d/%m")) else ""),
        div(tags$span(style = "margin-right:14px;", "Climatologia ERA5: ",
                      tags$b(style = if (cs$n_era5 < cs$n) "color:#C00000;" else "color:#2E7D32;", cs$n_era5, "/", cs$n)),
            tags$span(style = "margin-right:14px;", "Focos (NASA FIRMS): ",
                      tags$b(style = if (firms_ok) "color:#2E7D32;" else "color:#D97706;",
                             if (!is.null(rv$queimadas_erro)) "falha" else if (is.null(rv$queimadas)) "carregando…" else "ok")),
            tags$span("Calor sem leitura: ", tags$b(style = if (calor_sem > 0) "color:#D97706;" else "", calor_sem))))
  })

  output$tv_eventos <- renderUI({
    df <- estado(); pn <- panorama()
    n_col <- 4 + length(AXIS_IDS)
    cab <- tags$tr(tags$th("Concelho"), tags$th("Nível"),
                   lapply(AXIS_IDS, function(a) tags$th(AXES[[a]]$icone, tags$br(), AXES[[a]]$curto)),
                   tags$th("NPR"), tags$th("Vulnerab."))
    linhas <- list()
    for (il in ILHAS_ORDEM) {
      linhas[[length(linhas) + 1]] <- tags$tr(class = "ilha", tags$td(colspan = n_col, il))
      for (uid in CONCELHOS$id[CONCELHOS$ilha == il]) {
        x <- df[df$id == uid, ]; top <- pior_nivel(x$nivel); r <- pn[pn$id == uid, ]
        cels <- lapply(AXIS_IDS, function(a) {
          xa <- x[x$eixo == a, ]; l <- xa$nivel
          if (valido_nivel(l))
            tags$td(style = sprintf("background:%s;color:%s;font-weight:800;", LEVEL_COLOR[[l]], LEVEL_TXT[[l]]),
                    title = paste0(nivel_label(l), " · ", xa$resumo), LEVEL_NUM[[l]])
          else if (a %in% EVENTOS_INFO && !identical(xa$resumo, "sem dado"))
            tags$td(style = "background:#E2E8F0;color:#334155;", title = xa$resumo,
                    if (a == "sargaco" && grepl("^Encalhe", xa$resumo)) "● encalhe" else "i")
          else tags$td(style = "background:#F1F5F9;color:#94A3B8;", title = xa$resumo, "—")
        })
        ct <- vuln_classe(uid)
        linhas[[length(linhas) + 1]] <- tags$tr(
          class = "linha", onclick = ao_clicar(uid),
          tags$td(class = "nome", nome_unidade(uid)),
          tags$td(style = sprintf("background:%s;color:%s;font-weight:800;", nivel_cor(top), nivel_txt(top)), nivel_label(top)),
          cels,
          tags$td(style = sprintf("background:%s;color:%s;", risco_cor(r$categoria), risco_txt(r$categoria)),
                  if (is.na(r$npr)) "—" else paste0(r$npr, " · ", r$categoria)),
          tags$td(style = if (is.na(ct)) "" else sprintf("background:%s;color:%s;", VULN_COR[[ct]], VULN_TXT[[ct]]),
                  if (is.na(ct)) "—" else ct))
      }
    }
    tagList(tags$table(class = "tv-tab", cab, linhas),
            div(class = "nota", "O nível do concelho é o maior entre os eventos. Umidade e sargaço são informativos. ",
                "NPR = maior P × I (matriz 4 × 4). Vulnerabilidade: índice relativo do Censo 2021 (aba Vulnerabilidade)."))
  })

  ## ============================================================ SARGACO
  agendar(8, 360, "Copernicus Marine (sargaço)", function() {
    tryCatch({ d <- com_cache("sarg_data", 355, sarg_ultima_data)
               rv$sarg_data <- d$ultima; rv$sarg_inicio <- d$inicio; rv$sarg_erro <- NULL },
             error = function(e) rv$sarg_erro <- conditionMessage(e))
  })

  ## Escolha da semana (padrao: a composicao mais recente)
  ## ---- Serie do satelite: le o CSV gerado pelo script sargaco_cabo_verde.py
  ## reactiveFileReader confere o arquivo a cada 1 h e so rele se ele mudou
  sarg_metricas <- reactiveFileReader(60 * 60 * 1000, session, file.path("dados_sargaco", "sargaco_metricas.csv"),
                                      function(f) {
                                        if (!file.exists(f)) return(NULL)
                                        x <- tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
                                        if (is.null(x) || !nrow(x)) return(NULL)
                                        x$data <- as.Date(x$data)
                                        x
                                      })
  
  output$sarg_serie <- renderUI({
    x <- sarg_metricas()
    if (is.null(x)) return(div(class = "nota", "Ainda sem dados do satélite: rode o script sargaco_cabo_verde.py."))
    x <- x[x$dataset == "semanal", ]
    x <- tail(x[order(x$data), ], 30)                     ## ultimos 30 dias disponiveis
    if (!nrow(x)) return(div(class = "nota", "Sem dados da média semanal no CSV."))
    num <- function(v, d = 2) formatC(v, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
    w <- 760; h <- 230; ml <- 50; mr <- 10; mt <- 12; mb <- 34
    n <- nrow(x); bw <- (w - ml - mr) / n
    ymax <- max(0.5, max(x$pct_area_com_alga, na.rm = TRUE) * 1.15)
    sy <- function(v) mt + (1 - v / ymax) * (h - mt - mb)
    el <- character(0)
    for (t in pretty(c(0, ymax), 4)) if (t <= ymax) el <- c(el,
                                                            sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#E3E8EE"/>', ml, w - mr, sy(t), sy(t)),
                                                            sprintf('<text x="%d" y="%.1f" text-anchor="end" font-size="11" fill="#475569">%s%%</text>', ml - 6, sy(t) + 4, num(t, 1)))
    for (i in seq_len(n)) {
      x0 <- ml + (i - 1) * bw + 1; v <- x$pct_area_com_alga[i]; dia <- format(x$data[i], "%d/%m")
      if (!is.finite(v)) {                                 ## dia sem nenhuma leitura: barra cinza inteira
        el <- c(el, sprintf('<rect x="%.1f" y="%d" width="%.1f" height="%d" fill="#E5E7EB"><title>%s: sem leitura do satélite</title></rect>',
                            x0, mt, bw - 2, h - mt - mb, dia))
      } else {
        el <- c(el, sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="#B7791F" rx="2"><title>%s: %s%% do mar observado com detecção; %s km² de pixels com detecção; sem leitura em %s%% do recorte</title></rect>',
                            x0, sy(v), bw - 2, max(1, sy(0) - sy(v)), dia, num(v), num(x$area_com_alga_km2[i], 0), num(x$pct_sem_observacao[i], 1)))
        ## numero exato escrito em cima da barra (aparece sem precisar do mouse; letra menor quando ha muitas barras)
        el <- c(el, sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="%d" font-weight="700" fill="#1E293B">%s</text>',
                            x0 + bw / 2 - 1, sy(v) - 4, if (n > 20) 8 else 11, num(v)))
      }
      if (i == 1 || i == n || i %% max(1, round(n / 8)) == 0)
        el <- c(el, sprintf('<text x="%.1f" y="%d" text-anchor="middle" font-size="11" fill="#475569">%s</text>', x0 + bw / 2, h - mb + 16, dia))
    }
    ult <- max(x$data)
    tagList(
      HTML(sprintf('<svg viewBox="0 0 %d %d" width="100%%" style="display:block;max-height:340px;font-family:inherit">%s</svg>', w, h, paste(el, collapse = ""))),
      div(class = "nota",
          "Último dado do satélite: ", tags$b(format(ult, "%d/%m/%Y")), " (", as.integer(Sys.Date() - ult), " dias de atraso). ",
          "Cada barra é a média dos 7 dias anteriores. A faixa de mar colada à costa fica sem leitura: a alga já encostada na praia ",
          "não aparece aqui — para isso, use o registro de encalhes. Fonte: Copernicus Marine Service, MULTIOBS_GLO_BGC_SURFACE_NRT_015_016."))
  })
  
  output$sarg_data_ui <- renderUI({
    d <- rv$sarg_data
    if (is.null(d)) return(NULL)
    ini <- rv$sarg_inicio %||% (d - 60)
    if (!is.finite(ini)) ini <- d - 60
    div(style = "max-width:320px;",
        dateInput("sarg_semana", "Média dos 7 dias que terminam em", value = d, min = ini, max = d,
                  format = "dd/mm/yyyy", language = "pt-BR", width = "100%"))
  })
  sarg_dia <- reactive({
    d <- rv$sarg_data
    s <- input$sarg_semana
    if (!is.null(s) && !is.na(s) && !is.null(d) && s <= d) s else d
  })

  output$sarg_titulo <- renderText({
    ## data dos pontos baixados pelo script (CSV); se ainda nao houver, usa a imagem do servico
    pts <- sarg_pontos()
    if (!is.null(pts) && nrow(pts)) return(paste0("Sargaço por satélite — média semanal até ", format(max(pts$data), "%d/%m/%Y")))
    d <- sarg_dia()
    if (!is.null(d)) paste0("Sargaço por satélite — média semanal até ", format(d, "%d/%m/%Y"))
    else if (!is.null(rv$sarg_erro)) "Sargaço por satélite — Copernicus Marine indisponível"
    else "Sargaço por satélite — buscando a composição mais recente…"
  })

  ## Nomes das camadas do mapa de sargaco (aparecem na caixinha de liga/desliga)
  G_PTS <- "Sargaço detectado (pontos, NFAI)"
  G_SAT <- "Imagem do satélite (Copernicus)"
  G_ENC <- "Encalhes registrados"
  output$sarg_mapa <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 5)) |> addTiles() |> setView(lng = -24.0, lat = 16.0, zoom = 8) |>
      addLayersControl(overlayGroups = c(G_PTS, G_SAT, G_ENC), position = "topright",
                       options = layersControlOptions(collapsed = FALSE)) |>
      hideGroup(G_SAT)   ## a imagem fica desligada: os pontos ja mostram onde tem alga
  })
  ## O mapa so existe depois que a aba e aberta; as camadas entram quando ele fica pronto
  sarg_pronto <- reactiveVal(FALSE)
  observeEvent(input$sarg_mapa_center, sarg_pronto(TRUE), once = TRUE)
  ## Pixels com alga do ultimo dia da media semanal (CSV gravado pelo script sargaco_cabo_verde.py)
  sarg_pontos <- reactiveFileReader(60 * 60 * 1000, session, file.path("dados_sargaco", "sargaco_pontos_semanal.csv"),
                                    function(f) {
                                      if (!file.exists(f)) return(NULL)
                                      x <- tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
                                      if (is.null(x)) return(NULL)
                                      x$data <- as.Date(x$data)
                                      x
                                    })
  
  ## Camadas atualizadas sem recriar o mapa (evita perder o zoom ao trocar a semana)
  observe({
    req(sarg_pronto())
    d <- sarg_dia(); enc <- encalhes_recentes(30); pts <- sarg_pontos()
    m <- leafletProxy("sarg_mapa") |> clearGroup(G_SAT) |> clearGroup(G_ENC) |> clearGroup(G_PTS) |> removeControl("leg_pts")
    if (!is.null(d))
      m <- m |> addTiles(urlTemplate = sarg_tile_url("nfai", d), group = G_SAT,
                         attribution = "Copernicus Marine Service (CLS)",
                         options = tileOptions(maxNativeZoom = 10, maxZoom = 14, opacity = 1))
    ## Mapa de calor: um ponto por pixel com alga; cor = NFAI (amarelo = sinal fraco, vermelho = sinal forte)
    if (!is.null(pts) && nrow(pts)) {
      pal <- colorNumeric(c("#FFE08A", "#FDB863", "#F46D43", "#D73027", "#7F0000"), domain = range(pts$nfai))
      m <- m |>
        addCircleMarkers(lng = pts$longitude, lat = pts$latitude, radius = 4, stroke = FALSE,
                         fillColor = pal(pts$nfai), fillOpacity = 0.9, group = G_PTS,
                         label = sprintf("NFAI %s · semana até %s · %.3f° N, %.3f° O",
                                         formatC(pts$nfai, format = "f", digits = 4, decimal.mark = ","),
                                         format(pts$data, "%d/%m"), pts$latitude, abs(pts$longitude))) |>
        addLegend("bottomright", pal = pal, values = pts$nfai, opacity = 1, layerId = "leg_pts", group = G_PTS,
                  title = paste0("NFAI · semana até ", format(max(pts$data), "%d/%m")),
                  labFormat = labelFormat(digits = 3))
    }
    if (!is.null(enc) && nrow(enc)) {
      enc$lat <- CONCELHOS$lat[match(enc$concelho_id, CONCELHOS$id)]
      enc$lon <- CONCELHOS$lon[match(enc$concelho_id, CONCELHOS$id)]
      enc <- enc[is.finite(enc$lat), , drop = FALSE]
      if (nrow(enc)) m |> addCircleMarkers(lng = enc$lon, lat = enc$lat, radius = 9, color = "#ffffff", weight = 2,
                                           fillColor = "#1E3A8A", fillOpacity = 0.95, group = G_ENC,
                                           label = paste0("Encalhe registrado: ", enc$concelho, " — ",
                                                          format(data_iso(enc$data_observacao), "%d/%m"),
                                                          ifelse(nzchar(enc$local), paste0(" (", enc$local, ")"), "")))
    }
  })
  
  ## Numeros exatos da semana mostrada no mapa
  output$sarg_resumo_sat <- renderUI({
    x <- sarg_metricas()
    if (is.null(x)) return(NULL)
    x <- x[x$dataset == "semanal", ]
    if (!nrow(x)) return(NULL)
    u <- x[which.max(x$data), ]
    num <- function(v, d = 2) formatC(v, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
    div(class = "sarg-ponto",
        tags$b("Semana até ", format(u$data, "%d/%m/%Y"), ": "),
        num(u$pixels_com_alga, 0), " pixels com sargaço detectado · ",
        num(u$pct_area_com_alga), "% do mar observado · ",
        num(u$area_com_alga_km2, 0), " km² somando os pixels · NFAI médio ", num(u$nfai_medio_nas_algas, 4),
        " e máximo ", num(u$nfai_maximo, 4), ". Passe o mouse num ponto para ver o valor exato.")
  })
  ## Clique no mapa: procura o pixel com sargaco mais proximo nos pontos do script (mesmo dado do mapa)
  observeEvent(input$sarg_mapa_click, {
    cl <- input$sarg_mapa_click; pts <- sarg_pontos()
    if (is.null(cl)) return()
    if (is.null(pts) || !nrow(pts)) {
      leafletProxy("sarg_mapa") |> clearPopups() |> addPopups(cl$lng, cl$lat, "<b>Sem pontos de sargaço na última semana disponível</b>")
      return()
    }
    ## distancia aproximada (km) do clique ate cada pixel com alga
    dkm <- sqrt(((pts$latitude - cl$lat) * 111.32)^2 + ((pts$longitude - cl$lng) * 111.32 * cos(cl$lat * pi / 180))^2)
    k <- which.min(dkm)
    perto <- dkm[k] <= 2   ## tolerancia do clique: ate ~2 pixels (~2 km) do ponto
    dsem <- max(pts$data)
    res <- if (perto) list(situacao = "Sargaço detectado neste ponto", nfai = pts$nfai[k])
    else list(situacao = "Sem detecção de sargaço aqui (mar sem alga, nuvem ou faixa da costa)", nfai = NA)
    rv$sarg_ponto <- c(res, list(lat = cl$lat, lon = cl$lng, data = dsem))
    leafletProxy("sarg_mapa") |> clearPopups() |>
      addPopups(cl$lng, cl$lat, paste0("<b>", res$situacao, "</b>",
                                       if (perto) paste0("<br>NFAI = ", formatC(res$nfai, format = "f", digits = 4, decimal.mark = ","),
                                                         "<br>Semana até ", format(dsem, "%d/%m/%Y")) else ""))
  })
  output$sarg_ponto <- renderUI({
    p <- rv$sarg_ponto
    if (is.null(p)) return(div(class = "sarg-ponto", "Clique no mar, perto da costa, para consultar o pixel do satélite (média semanal, ~1 km)."))
    div(class = "sarg-ponto",
        tags$b(p$situacao), " · ", sprintf("%.3f° N, %.3f° O", p$lat, abs(p$lon)),
        " · semana até ", format(p$data, "%d/%m/%Y"),
        if (is.finite(p$nfai) && p$nfai > -0.5) paste0(" · NFAI = ", formatC(p$nfai, format = "f", digits = 4)) else "")
  })

  observeEvent(input$sarg_salvar, {
    uid <- input$sarg_conc
    if (is.null(input$sarg_data) || is.na(input$sarg_data) || input$sarg_data > hoje_cv())
      return(showNotification("Informe uma data de observação válida (não pode ser futura).", type = "error"))
    novo <- data.frame(registrado_em = fmt_time(Sys.time()), data_observacao = format(input$sarg_data),
                       ilha = CONCELHOS$ilha[match(uid, CONCELHOS$id)], concelho_id = uid, concelho = nome_unidade(uid),
                       local = trimws(input$sarg_local %||% ""), odor = input$sarg_odor, fonte = input$sarg_fonte,
                       descricao = trimws(input$sarg_desc %||% ""), stringsAsFactors = FALSE)
    reg <- rbind(novo, load_sarg())
    save_sarg(reg); rv$sarg <- reg
    add_log_entry(uid, "Sargaço", "registro manual", NA_character_,
                  paste0("Encalhe em ", format(input$sarg_data, "%d/%m/%Y"),
                         if (nzchar(novo$local)) paste0(" (", novo$local, ")") else "", "; fonte: ", novo$fonte, "."))
    updateTextInput(session, "sarg_local", value = ""); updateTextAreaInput(session, "sarg_desc", value = "")
    showNotification("Encalhe registrado.", type = "message")
  })

  sarg_ordenado <- reactive({
    r <- rv$sarg
    if (is.null(r) || !nrow(r)) return(r)
    r[order(data_iso(r$data_observacao), decreasing = TRUE), , drop = FALSE]
  })

  output$sarg_tabela <- renderDT({
    r <- sarg_ordenado()
    if (is.null(r) || !nrow(r))
      return(datatable(data.frame(Situação = "Nenhum encalhe registrado."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    datatable(data.frame(Data = format(data_iso(r$data_observacao), "%d/%m/%Y"), Ilha = r$ilha, Concelho = r$concelho,
                         Local = r$local, Odor = r$odor, Fonte = r$fonte, `Descrição` = r$descricao, check.names = FALSE),
              rownames = FALSE, selection = "single", options = list(pageLength = 8, scrollX = TRUE))
  })

  observeEvent(input$sarg_excluir, {
    s <- input$sarg_tabela_rows_selected
    if (!length(s)) return(showNotification("Selecione uma linha da tabela.", type = "warning"))
    showModal(modalDialog(title = "Excluir este registro de encalhe?", "A exclusão fica anotada no Registro de leituras.",
                          footer = tagList(modalButton("Cancelar"), actionButton("sarg_excluir_ok", "Excluir", class = "btn-danger"))))
  })
  observeEvent(input$sarg_excluir_ok, {
    removeModal()
    s <- input$sarg_tabela_rows_selected; r <- sarg_ordenado()
    if (!length(s) || is.null(r) || s > nrow(r)) return()
    alvo <- r[s, ]
    reg <- load_sarg()
    k <- which(reg$registrado_em == alvo$registrado_em & reg$concelho_id == alvo$concelho_id &
                 reg$data_observacao == alvo$data_observacao)[1]
    if (!is.na(k)) {
      reg <- reg[-k, , drop = FALSE]; save_sarg(reg); rv$sarg <- reg
      add_log_entry(alvo$concelho_id, "Sargaço", "registro manual (exclusão)", NA_character_,
                    paste0("Excluído o encalhe de ", format(data_iso(alvo$data_observacao), "%d/%m/%Y"), "."))
    }
  })

  output$sarg_csv <- downloadHandler(
    filename = function() paste0("encalhes-sargaco-", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) readr::write_excel_csv2(rv$sarg, file))

  ## ============================================================ VULNERABILIDADE (dados do INE embutidos)
  DIM_COR <- c("Exposição" = "#7E57C2", "Sensibilidade" = "#C2185B", "Capacidade de adaptação" = "#F9A825")

  ## Ranking: barra = indice; cada cor = quanto cada dimensao contribui
  output$vuln_ranking <- renderUI({
    if (!isTRUE(VULN$ok)) return(div(class = "nota", "Sem dados."))
    o <- order(-VULN$tab$indice)
    t <- VULN$tab[o, ]; cb <- VULN$contrib[o, , drop = FALSE]
    tagList(
      svg_barras(rotulos = nome_curto(t$id), seg = cb, cores = unname(DIM_COR[colnames(cb)]),
                 textos = paste0(formatC(t$indice, format = "f", digits = 2, decimal.mark = ","), " · ", t$classe),
                 legenda = list(list(rot = "Exposição", cor = DIM_COR[[1]]), list(rot = "Sensibilidade", cor = DIM_COR[[2]]),
                                list(rot = "Falta de adaptação", cor = DIM_COR[[3]])), linha = 21),
      div(class = "nota", "Classes por quintil (relativas). A parte roxa (exposição) cresce com o número de habitantes e de edifícios; ",
          "a rosa (sensibilidade) mostra condições de moradia e da população; a amarela, a falta de capacidade de adaptação."))
  })

  ## Mapa de calor: cada celula = posicao do concelho naquela variavel (0 = melhor, 1 = pior), com o valor real escrito
  output$vuln_heatmap <- renderUI({
    if (!isTRUE(VULN$ok)) return(div(class = "nota", "Sem dados."))
    d <- vuln_dados(); Y <- VULN$Y
    o <- order(-VULN$tab$indice); ids <- VULN$tab$id[o]
    vs <- VULN$usadas
    cab <- tags$tr(tags$th("Concelho"), tags$th("Índice"),
                   lapply(vs, function(v) tags$th(title = VULN_VARS$rotulo[VULN_VARS$var == v], VULN_CURTO[[v]])))
    linhas <- lapply(ids, function(uid) {
      ct <- VULN$tab$classe[VULN$tab$id == uid]
      tags$tr(tags$td(class = "nome", nome_curto(uid)),
              tags$td(style = sprintf("background:%s;color:%s;font-weight:700;", VULN_COR[[ct]], VULN_TXT[[ct]]),
                      formatC(VULN$tab$indice[VULN$tab$id == uid], format = "f", digits = 2, decimal.mark = ",")),
              lapply(vs, function(v) {
                y <- as.numeric(Y[[v]][Y$id == uid]); val <- d[[v]][d$id == uid]
                bg <- escala_cor(y)
                tags$td(style = sprintf("background:%s;color:%s;", bg, cor_texto(bg)),
                        title = paste0(VULN_VARS$rotulo[VULN_VARS$var == v], ": ", format(val, big.mark = ".", decimal.mark = ",")),
                        if (v %in% c("n_edificacoes", "n_habitantes")) format(round(val), big.mark = ".", decimal.mark = ",") else
                          formatC(val, format = "f", digits = 1, decimal.mark = ","))
              }))
    })
    tagList(div(style = "overflow-x:auto;", tags$table(class = "hm-tab", cab, linhas)),
            legenda_escala("melhor situação relativa", "pior situação relativa"),
            div(class = "nota", "Valores do Censo 2021 (%, exceto contagens e taxa de dependência). * Nessas duas colunas o número mostra ",
                "a % com eletricidade e com ensino secundário ou superior; a cor fica mais escura quando essa % é menor."))
  })

  output$vuln_pesos_graf <- renderUI({
    if (!isTRUE(VULN$ok)) return(div(class = "nota", "Sem dados."))
    p <- VULN$pesos[order(-VULN$pesos$peso), ]
    svg_barras(rotulos = unname(VULN_CURTO[VULN_VARS$var[match(p$variavel, VULN_VARS$rotulo)]]), seg = matrix(p$peso * 100, ncol = 1),   ## nomes curtos
               cores = matrix(unname(DIM_COR[p$dimensao]), ncol = 1),
               textos = paste0(formatC(p$peso * 100, format = "f", digits = 1, decimal.mark = ","), "%"),
               legenda = list(list(rot = "Exposição", cor = DIM_COR[[1]]), list(rot = "Sensibilidade", cor = DIM_COR[[2]]),
                              list(rot = "Adaptação", cor = DIM_COR[[3]])), w = 520, ml = 140, mr = 50, linha = 20)
  })

  output$vuln_fora <- renderUI({
    if (!length(VULN$fora)) return(NULL)
    div(class = "nota", tags$b("Fora do cálculo: "), paste(VULN$fora, collapse = "; "), ".")
  })

  output$vuln_dados_tab <- renderDT({
    d <- vuln_dados()
    d$Concelho <- nome_unidade(d$id)
    vars <- VULN_VARS[VULN_VARS$var %in% names(d), ]
    t <- d[, c("Concelho", vars$var)]
    names(t) <- c("Concelho", vars$rotulo)
    datatable(t, rownames = FALSE, options = list(dom = "t", pageLength = 22, scrollX = TRUE))
  })

  output$vuln_mapa <- renderLeaflet({
    m <- leaflet() |> addTiles() |> setView(lng = -24.0, lat = 16.0, zoom = 8)
    if (!isTRUE(VULN$ok)) return(m)
    t <- merge(as.data.frame(CONCELHOS), VULN$tab[, c("id", "indice", "classe")], by = "id")
    m |> addCircleMarkers(lng = t$lon, lat = t$lat, radius = 12, color = "#ffffff", weight = 2,
                          fillColor = unname(VULN_COR[t$classe]), fillOpacity = 0.95,
                          label = paste0(t$unidade, " — ", t$classe, " (", t$indice, ")")) |>
      addLegend("bottomleft", colors = unname(VULN_COR), labels = names(VULN_COR), opacity = 1, title = "Vulnerabilidade relativa")
  })

  ## ============================================================ CLIMA E SAUDE (dados do Ministerio da Saude e do INE)
  saude <- indicadores_saude()

  output$cs_resumo <- renderUI({
    df <- estado()
    n_at <- sum(vapply(CONCELHOS$id, function(uid) nivel_concelho(df, uid) %in% NIVEIS_ATIVOS, logical(1)))
    div(class = "regra", style = "font-size:.95rem;",
        tags$b("Situação agora: "), n_at, if (n_at == 1) " concelho" else " concelhos", " com nível ≥ 1. ",
        "A tabela cruza o evento climático de hoje com a linha de base de saúde de cada concelho (dados oficiais mais recentes publicados). ",
        "Ela ajuda a priorizar onde reforçar a vigilância; o painel não mede casos em tempo real.")
  })

  ## Indicadores do mapa de calor (coluna, rotulo, "maior = pior"?)
  CS_IND <- list(
    list(v = "pct_65", rot = "% 65+", pior_alto = TRUE),
    list(v = "pct_m5", rot = "% < 5", pior_alto = TRUE),
    list(v = "taxa_mort_1000", rot = "Mortalidade /1000", pior_alto = TRUE),
    list(v = "mort_circ_10mil", rot = "Óbitos circulat. /10 mil", pior_alto = TRUE),
    list(v = "mort_resp_10mil", rot = "Óbitos respirat. /10 mil", pior_alto = TRUE),
    list(v = "tx_ira_m5", rot = "IRA < 5 /10 mil", pior_alto = TRUE),
    list(v = "tx_diarreia_m5", rot = "Diarreia < 5 /10 mil", pior_alto = TRUE),
    list(v = "pct_sem_sanita", rot = "Sem sanita %", pior_alto = TRUE),
    list(v = "efetivos_10mil", rot = "Profissionais /10 mil", pior_alto = FALSE))
  ordem_cs <- function(df) {
    nv <- vapply(CONCELHOS$id, function(uid) { l <- nivel_concelho(df, uid); if (valido_nivel(l)) LEVEL_NUM[[l]] else -1 }, numeric(1))
    CONCELHOS$id[order(-nv, CONCELHOS$unidade)]
  }

  output$cs_heatmap <- renderUI({
    df <- estado(); ids <- ordem_cs(df)
    rel <- lapply(CS_IND, function(ind) { r <- pos_rel(saude[[ind$v]]); if (ind$pior_alto) r else 1 - r })
    cab <- tags$tr(tags$th("Concelho"), tags$th("Nível hoje"), tags$th("Eventos ≥ 1"),
                   lapply(CS_IND, function(ind) tags$th(ind$rot)), tags$th("Vulnerab."))
    linhas <- lapply(ids, function(uid) {
      top <- nivel_concelho(df, uid); x <- df[df$id == uid, ]
      at <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
      k <- match(uid, saude$id); ct <- vuln_classe(uid)
      tags$tr(tags$td(class = "nome", nome_curto(uid),
                      if (isTRUE(saude$delegacia_inferida[k])) tags$sup(title = "Delegacia associada pelo painel", "†")),
              tags$td(style = sprintf("background:%s;color:%s;font-weight:800;", nivel_cor(top), nivel_txt(top)), nivel_label(top)),
              tags$td(style = "background:#F8FAFC;", if (length(at)) paste(vapply(at, function(a) AXES[[a]]$icone, ""), collapse = " ") else "—"),
              lapply(seq_along(CS_IND), function(j) {
                val <- saude[[CS_IND[[j]]$v]][k]; bg <- escala_cor(rel[[j]][k])
                tags$td(style = sprintf("background:%s;color:%s;", bg, cor_texto(bg)), fmt_val(val, 1))
              }),
              tags$td(style = if (is.na(ct)) "" else sprintf("background:%s;color:%s;", VULN_COR[[ct]], VULN_TXT[[ct]]),
                      if (is.na(ct)) "—" else ct))
    })
    tagList(div(style = "overflow-x:auto;", tags$table(class = "hm-tab", cab, linhas)),
            legenda_escala("situação melhor", "situação pior (em profissionais, menos é pior)"))
  })

  output$cs_tabela <- renderDT({
    df <- estado()
    t <- do.call(rbind, lapply(ordem_cs(df), function(uid) {
      top <- nivel_concelho(df, uid); x <- df[df$id == uid, ]
      at <- x$eixo[!is.na(x$nivel) & x$nivel %in% NIVEIS_ATIVOS]
      sd <- saude[saude$id == uid, ]
      data.frame(Concelho = nome_unidade(uid), `Nível` = nivel_label(top),
                 `Eventos ≥ 1` = if (length(at)) paste(vapply(at, function(a) AXES[[a]]$curto, ""), collapse = ", ") else "—",
                 `% 65+` = sd$pct_65, `% < 5` = sd$pct_m5, `Mortalidade /1000` = sd$taxa_mort_1000,
                 `Óbitos circulatórios` = sd$obitos_circ, `Óbitos respiratórios` = sd$obitos_resp,
                 `IRA < 5 /10 mil` = sd$tx_ira_m5, `Diarreia < 5 /10 mil` = sd$tx_diarreia_m5,
                 `Sem sanita %` = sd$pct_sem_sanita, `Profissionais /10 mil` = sd$efetivos_10mil,
                 Vulnerabilidade = vuln_classe(uid), check.names = FALSE, stringsAsFactors = FALSE)
    }))
    datatable(t, rownames = FALSE, options = list(dom = "t", pageLength = 22, scrollX = TRUE))
  })

  output$cs_nota_tabela <- renderUI(div(class = "nota",
    "% 65+ e % < 5 e alojamentos sem sanita: Censo 2021. Mortalidade, óbitos por causa e profissionais: Relatório Estatístico 2022 (Tab. 27, 42 e 154). ",
    "IRA e diarreia em menores de 5 anos: notificações de 2022 por Delegacia de Saúde (Tab. 46) por 10 mil crianças de 0 a 4 anos (Censo 2021) da área da delegacia; ",
    "uma criança pode ter mais de um episódio no ano. † Concelho sem delegacia própria em 2022, associado pelo painel à delegacia vizinha (a confirmar)."))

  output$cs_barras <- renderUI({
    v <- input$cs_indicador %||% "tx_ira_m5"
    df <- estado()
    val <- saude[[v]]; o <- order(-val)
    ids <- saude$id[o]
    cores <- vapply(ids, function(uid) nivel_cor(nivel_concelho(df, uid)), "")
    tagList(
      svg_barras(rotulos = nome_curto(ids), seg = matrix(val[o], ncol = 1), cores = matrix(cores, ncol = 1),
                 textos = vapply(val[o], function(z) fmt_val(z, 1), ""),
                 legenda = lapply(LEVELS, function(l) list(rot = LEVEL_LABEL[[l]], cor = LEVEL_COLOR[[l]])), linha = 21),
      div(class = "nota", "A barra mostra o indicador de saúde (linha de base); a cor mostra o nível climático de hoje no concelho. ",
          "Concelho com barra longa e cor quente é prioridade para reforçar a vigilância."))
  })

  output$cs_mapa <- renderLeaflet({
    v <- input$cs_indicador %||% "tx_ira_m5"
    t <- merge(as.data.frame(CONCELHOS), saude[, c("id", v)], by = "id")
    val <- t[[v]]
    pal <- colorNumeric(ESCALA_CALOR, domain = range(val, na.rm = TRUE))
    leaflet() |> addTiles() |> setView(lng = -24.0, lat = 16.0, zoom = 8) |>
      addCircleMarkers(lng = t$lon, lat = t$lat, radius = 12, color = "#ffffff", weight = 2,
                       fillColor = pal(val), fillOpacity = 0.95,
                       label = paste0(t$unidade, ": ", formatC(val, format = "f", digits = 1, decimal.mark = ","))) |>
      addLegend("bottomleft", pal = pal, values = val, opacity = 1, labFormat = labelFormat(big.mark = " ", digits = 1))
  })

  ## Notificacoes por delegacia: taxa por 10 mil habitantes da area da delegacia, por agravo
  output$cs_notif_graf <- renderUI({
    nd <- as.data.frame(NOTIF_DELEGACIA_2022)
    c21 <- as.data.frame(CENSO2021); c21$delegacia <- unname(DELEGACIA_DE[c21$id])
    popd <- tapply(c21$pop, c21$delegacia, sum)
    pd <- as.numeric(popd[nd$delegacia])
    m <- cbind(Diarreia = (nd$diarreia_m5 + nd$diarreia_5mais) / pd * 1e4,
               IRA = (nd$ira_m5 + nd$ira_5mais) / pd * 1e4,
               Pneumonia = (nd$pneumonia_m5 + nd$pneumonia_5mais) / pd * 1e4,
               `Síndrome gripal` = (nd$gripal_m5 + nd$gripal_5mais) / pd * 1e4)
    nomes <- vapply(nd$delegacia, function(d) paste(nome_curto(names(DELEGACIA_DE)[DELEGACIA_DE == d]), collapse = " + "), "")
    o <- order(-rowSums(m))
    cores <- c("#8D6E63", "#E53935", "#6A1B9A", "#1E88E5")
    tagList(
      svg_barras(rotulos = nomes[o], seg = m[o, , drop = FALSE], cores = cores,
                 textos = formatC(rowSums(m)[o], format = "f", digits = 0, big.mark = ".", decimal.mark = ","),
                 legenda = lapply(seq_along(cores), function(j) list(rot = colnames(m)[j], cor = cores[j])),
                 ml = 300, linha = 21),
      div(class = "nota", "Notificações por 10 mil habitantes da área de cada Delegacia de Saúde (todas as idades), 2022. ",
          "Ajuda a ver onde a carga de doenças respiratórias e diarreicas já era alta antes de um evento climático."))
  })

  output$cs_notif <- renderDT({
    nd <- as.data.frame(NOTIF_DELEGACIA_2022)
    conc <- vapply(nd$delegacia, function(d) paste(nome_curto(names(DELEGACIA_DE)[DELEGACIA_DE == d]), collapse = " + "), "")
    datatable(data.frame(Delegacia = conc, `Diarreia < 5` = nd$diarreia_m5, `Diarreia 5+` = nd$diarreia_5mais,
                         `IRA < 5` = nd$ira_m5, `IRA 5+` = nd$ira_5mais,
                         `Pneumonia` = nd$pneumonia_m5 + nd$pneumonia_5mais,
                         `Síndrome gripal` = nd$gripal_m5 + nd$gripal_5mais,
                         Meningite = nd$meningite, `Paludismo importado` = nd$paludismo_importado, check.names = FALSE),
              rownames = FALSE, options = list(dom = "t", pageLength = 19, scrollX = TRUE))
  })

  output$cs_eventos <- renderUI({
    df <- estado()
    soma <- function(ids, col) sum(saude[[col]][saude$id %in% ids], na.rm = TRUE)
    cartoes <- lapply(AXIS_IDS, function(a) {
      cs <- CLIMA_SAUDE[[a]]
      x <- df[df$eixo == a, ]
      if (a %in% EVENTOS_INFO) {
        afet <- if (a == "sargaco") x$id[grepl("^Encalhe", x$resumo)] else character(0)
        borda <- "#475569"
        situ <- if (a == "sargaco") paste0("Encalhes registrados (7 dias): ",
                                            if (length(afet)) paste(nome_curto(afet), collapse = ", ") else "nenhum")
                else "Só informativo."
      } else {
        afet <- x$id[x$nivel %in% NIVEIS_ATIVOS]
        borda <- nivel_cor(pior_nivel(x$nivel))
        situ <- paste0("Concelhos com nível ≥ 1: ", if (length(afet)) paste(nome_curto(afet), collapse = ", ") else "nenhum")
      }
      ## Linha de base de saude nos concelhos afetados (dados oficiais)
      base <- if (length(afet)) switch(a,
                                       calor = paste0(format(soma(afet, "a65"), big.mark = ".", decimal.mark = ","), " pessoas com 65+ anos (Censo 2021); ",
                       soma(afet, "obitos_circ"), " óbitos por doenças do aparelho circulatório em 2022."),
        ar = paste0(format(soma(afet, "a04"), big.mark = ".", decimal.mark = ","), " crianças com menos de 5 anos (Censo 2021); ",
                    soma(afet, "obitos_resp"), " óbitos por doenças do aparelho respiratório em 2022."),
        chuva = paste0(format(soma(afet, "pop"), big.mark = ".", decimal.mark = ","), " habitantes; nesses concelhos, alojamentos sem sanita ou latrina variam de ",
                       fmt_val(min(CENSO2021$pct_sem_sanita[CENSO2021$id %in% afet]), 1, "%"), " a ",
                       fmt_val(max(CENSO2021$pct_sem_sanita[CENSO2021$id %in% afet]), 1, "%"), " (Censo 2021)."),
        incendio = paste0(format(soma(afet, "pop"), big.mark = "."), " habitantes nos concelhos com focos próximos."),
        sargaco = paste0(format(soma(afet, "pop"), big.mark = "."), " habitantes nos concelhos com encalhe registrado."),
        NULL) else NULL
      div(class = "cs-card", style = sprintf("border-left-color:%s;", borda),
          tags$h5(AXES[[a]]$icone, " ", AXES[[a]]$evento),
          div(class = "cs-l", tags$b(situ)),
          if (!is.null(base)) div(class = "cs-l", tags$b("Linha de base: "), base),
          div(class = "cs-l", tags$b("Efeitos na saúde: "), cs$efeitos),
          div(class = "cs-l", tags$b("Mais sensíveis: "), cs$grupos),
          div(class = "cs-l", tags$b("O que vigiar: "), cs$vigiar),
          div(class = "cs-f", "Fontes: ", cs$fontes))
    })
    div(class = "cs-grid", cartoes)   ## 2 colunas sem buracos (CSS .cs-grid)
  })

}

shinyApp(ui = ui, server = server)