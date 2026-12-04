# Painel de Monitoramento Clima e Saúde — Cabo Verde

Painel em **R Shiny** para a vigilância de **eventos climáticos com impacto na saúde** nos **22 concelhos de Cabo Verde**. O painel junta previsão do tempo, qualidade do ar, focos de calor, chuva intensa e sargaço, e **sugere um nível operacional (0 a 3)** por concelho, para apoiar a decisão da Sala de Situação de Saúde.

Foi adaptado do *Painel de Alerta El Niño 2026–2027* da Sala de Situação de Saúde da Faculdade de Ciências da Saúde da UnB (SDS/FS), no contexto da cooperação com o Instituto Nacional de Saúde Pública de Cabo Verde (INSP).

> O painel **não recebe dados de notificação de doenças**, porque a vigilância dos agravos fica com o INSP. Só usa dados climáticos e ambientais abertos e dados agregados do Censo.

---

## Magnitude

| Item | Valor |
|---|---|
| Código | cerca de 4.300 linhas de R (`app.R`) e um script Python para o sargaço |
| Território | 9 ilhas e 22 concelhos |
| Eventos monitorados | 6: calor extremo, baixa umidade, focos de calor (incêndios), qualidade do ar, chuva intensa e sargaço |
| Abas | Nacional (modo TV), Concelho, Previsão, Indicadores, Mapa, Risco, Sargaço, Vulnerabilidade, Saúde, Boletim, Registro e Metodologia |
| Fontes | Open-Meteo, ERA5 (Copernicus), CAMS (Copernicus), NASA FIRMS, Copernicus Marine e INE (Censo 2021) |
| Saídas | Painel interativo, modo TV para a Sala de Situação e **boletim técnico em A4** |

## Como foi pensado (lógica)

```
 APIs abertas (atualização automática)          Dados de referência
 ├─ Open-Meteo: previsão, UR, chuva, vento       ├─ ERA5 1991–2020 → percentis locais (cache)
 ├─ CAMS: MP10 e MP2,5                            ├─ INE Censo 2021 → vulnerabilidade
 ├─ NASA FIRMS: focos de calor                    └─ Registro manual da Sala (encalhe de sargaço)
 └─ Copernicus Marine: NFAI (script Python)
                     │
                     ▼
   Regra por evento → nível sugerido 0–3 por concelho
                     │
                     ▼
   Matriz de risco 4 × 4 (Possibilidade × Impacto)
                     │
                     ▼
   Visão nacional (TV) · Concelho · Boletim
```

**Níveis operacionais.** O painel **sugere** o nível com base nos dados climáticos. A **decisão operacional é da Sala de Situação**, que pode registrar um nível manual.

| Nível | Significado |
|---|---|
| **0** | Sem sinal acima dos limiares: monitorização de rotina |
| **1** | Evento em curso ou previsto no concelho |
| **2** | Evento de maior intensidade |
| **3** | Evento extremo e persistente. Para focos de calor e chuva, só por decisão manual |

**Regras por evento.** Os limiares usam **percentis locais de cada concelho** sempre que possível, e não valores fixos importados de outros países.

| Evento | Regra | Base científica |
|---|---|---|
| **Calor extremo** | Tmáx > P90 local por 2 ou mais dias = nível 1 (também com onda prevista ou em curso). Tmáx > P95 e Tmín > P90 por 3 ou mais dias = nível 2. A mesma condição por 5 ou mais dias = nível 3 | WSDI (≥ 3 dias com Tmáx > P90), como no cliMAPAS-CV (INGT, 2025). Percentis do ERA5 1991–2020 com janela de 5 dias |
| **Baixa umidade** | Só informativo: compara a UR mínima prevista com o P10 local | Índices ETCCDI. Não há limiar validado para Cabo Verde |
| **Focos de calor** | Foco a até 10 km da sede do concelho = nível 1; a até 1 km = nível 2 | NASA FIRMS, últimas 24 h (raios provisórios) |
| **Qualidade do ar** | MP10 > 45 ou MP2,5 > 15 µg/m³ = nível 1; MP10 > 100 ou MP2,5 > 50 = nível 2; MP10 > 150 ou MP2,5 > 75 = nível 3 (média de 24 h) | Diretrizes de qualidade do ar da OMS (2021) e metas intermediárias 1 e 2 |
| **Chuva intensa** | ≥ 20 mm no dia = nível 1; ≥ 50 mm = nível 2 | ETCCDI/CLIMDEX (R20mm) e CCKP/Banco Mundial (r50mm) |
| **Sargaço** | Só informativo: detecção por satélite e registro de encalhes | Índice NFAI do Copernicus Marine. Não há limiar de risco validado |

Índices como **EHF** (Nairn & Fawcett, 2015), **UTCI** (Bröde et al., 2012) e **índice de calor do NWS** (Rothfusz, 1990) aparecem **só como informação**. Eles foram validados em outros climas e não definem o nível até haver validação com o INMG e o INSP. Essa escolha está declarada no próprio código (`EHF_DEFINE_NIVEL <- FALSE`, `UTCI_DEFINE_NIVEL <- FALSE`).

**Matriz de risco.** O nível de risco é **NR = Possibilidade (1–4) × Impacto de referência (1–4)**, de 1 a 16. As categorias são: baixo (1–4), moderado (6–8), alto (9–12) e muito alto (16). O impacto de referência de cada evento é provisório até validação com o INMG, o INSP e a Proteção Civil.

**Índice de vulnerabilidade.** Segue o mesmo método do cliMAPAS-CV (INGT, 2025, secção 5.1.3):
- As variáveis do Censo 2021 são agrupadas em três dimensões: exposição, sensibilidade e capacidade de adaptação.
- Cada variável é normalizada de 0 a 1 e recebe peso pelo **método da entropia**.
- O índice final vai de 0 a 1 e é classificado em quintis.

**Climatologia em cache.** Os percentis do ERA5 de cada concelho são baixados uma vez e guardados em `cache_climatologia/`. Assim o painel abre rápido e não sobrecarrega a API.

**Sargaço (Python).** O `sargaco_cabo_verde.py` baixa o recorte de Cabo Verde do produto `MULTIOBS_GLO_BGC_SURFACE_NRT_015_016` do Copernicus Marine e calcula métricas diárias e semanais do NFAI. O resultado é gravado em `dados_sargaco/`, e o painel relê esses arquivos a cada hora.

## Estrutura do repositório

```
painel-clima-saude-cabo-verde/
├── app.R                    # painel
├── sargaco_cabo_verde.py    # coleta do índice de sargaço (Copernicus Marine)
├── .Renviron.example        # modelo da chave do NASA FIRMS
├── www/                     # logos (Cabo Verde, INSP, SDS/UnB)
└── dados_sargaco/           # (gerada pelo script) — não vai para o GitHub
```

## Como replicar

1. **Pacotes do R:**

   ```r
   install.packages(c("shiny","bslib","leaflet","DT","httr","jsonlite","readr","tibble"))
   ```

2. **Chave do NASA FIRMS** (gratuita, para os focos de calor). Peça a chave em firms.modaps.eosdis.nasa.gov. Copie o `.Renviron.example` para `.Renviron`, cole a chave e reinicie o R. **Nunca coloque a chave no código.**
3. **Sargaço (opcional):**

   ```bash
   pip install --user copernicusmarine xarray netCDF4 pandas numpy
   copernicusmarine login
   python3 sargaco_cabo_verde.py
   ```

   Para manter os dados atualizados, agende o script uma vez por dia (cron no servidor).
4. Abra o `app.R` no RStudio e clique em **Run App**. Na primeira execução, a climatologia ERA5 é baixada e guardada em cache.

Para adaptar a outro país ou região, troque a tabela `CONCELHOS` (nome, ilha e coordenadas) e as variáveis do Censo usadas no índice de vulnerabilidade.

## Principais referências

- INGT. *cliMAPAS-CV*, 2025.
- WHO. *WHO global air quality guidelines*, 2021.
- Hersbach H. et al. The ERA5 global reanalysis. *Q J R Meteorol Soc*, 2020. doi:10.1002/qj.3803
- Nairn J., Fawcett R. The Excess Heat Factor. *IJERPH*, 2015. doi:10.3390/ijerph120100227
- Bröde P. et al. Deriving the operational procedure for the UTCI. *Int J Biometeorol*, 2012. doi:10.1007/s00484-011-0454-1
- Copernicus Marine. *Floating Sargassum algae detection index*. doi:10.48670/mds-00363
- INE Cabo Verde. *Recenseamento Geral da População e Habitação 2021*.

## Autoria

**Kamilla Araújo Leite** — Sanitarista, Residência Multiprofissional em Vigilância em Saúde (UnB/FS).
Sala de Situação de Saúde — Faculdade de Ciências da Saúde, Universidade de Brasília (SDS/FS/UnB).
