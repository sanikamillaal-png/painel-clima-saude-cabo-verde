#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Monitoramento de sargaco em Cabo Verde - Copernicus Marine Service (CMEMS)
===========================================================================

O que este script faz, na ordem:
  1. Baixa so o recorte de Cabo Verde (14-18 N, 26-22 W) dos ultimos N dias
     do produto MULTIOBS_GLO_BGC_SURFACE_NRT_015_016 (indice NFAI), em NetCDF.
  2. Le o NetCDF com xarray e calcula, para cada dia, metricas simples.
  3. Acrescenta as metricas num CSV (sem duplicar dias ja salvos), que o painel le.

Fonte dos dados
  Copernicus Marine Service, produto MULTIOBS_GLO_BGC_SURFACE_NRT_015_016
  (CLS; DOI 10.48670/mds-00363). Variaveis usadas, conforme o catalogo STAC do produto:
    - nfai       : Normalized Floating Algae Index
    - flag_nfai  : 0 = oceano sem algas; 1 = sem observacao, nuvem ou terra;
                   32767 = observacao valida (pixel com indice de alga)

Autenticacao (NUNCA coloque usuario/senha neste arquivo)
  Rode uma vez no terminal:   copernicusmarine login
  Isso grava as credenciais em ~/.copernicusmarine/. O script encontra sozinho.
  Para conferir:              copernicusmarine login --check-credentials-valid

Instalacao (Python 3.9 ou mais novo; no servidor sem sudo, use --user)
  pip install --user copernicusmarine xarray netCDF4 pandas numpy

Uso
  python3 sargaco_cabo_verde.py                    # diario (OLCI), ultimos 7 dias
  python3 sargaco_cabo_verde.py --dias 14          # ultimos 14 dias
  python3 sargaco_cabo_verde.py --dataset semanal  # media semanal multi-satelite
  python3 sargaco_cabo_verde.py --saida /srv/shiny-server/painel_cabo_verde/dados_sargaco

Codigos de saida (uteis no agendamento):
  0 = ok | 1 = erro de download/credencial | 2 = erro ao ler/processar o arquivo
"""

import argparse
import logging
import sys
from datetime import datetime, timedelta, timezone
from pathlib import Path

import numpy as np
import pandas as pd
import xarray as xr

# -----------------------------------------------------------------------------
# Configuracao
# -----------------------------------------------------------------------------
## Recorte de Cabo Verde
BBOX = dict(minimum_latitude=14.0, maximum_latitude=18.0,
            minimum_longitude=-26.0, maximum_longitude=-22.0)

## Conjuntos de dados (ID sem o sufixo de versao; o toolbox escolhe a versao mais recente)
DATASETS = {
    ## Diario, Sentinel-3 OLCI, grade de 0,0025 grau (~280 m). Mais detalhe e mais atual,
    ## mas com mais buracos por nuvem.
    "diario": "cmems_obs-mob_glo_bgc_nrt_mr_olci_P1D-i",
    ## Media de 7 dias, varios satelites, grade de 0,01 grau (~1,1 km). Menos buracos.
    "semanal": "cmems_obs-mob_glo_bgc_nrt_mr_multi_P7D-m",
}
VARIAVEIS = ["nfai", "flag_nfai"]

## Valores da flag_nfai (catalogo STAC do produto)
FLAG_SEM_ALGA = 0       # algae_free_ocean
FLAG_SEM_OBS = 1        # no_observations_or_cloud_or_land
FLAG_VALIDO = 32767     # valid_observation  -> pixel com indice de alga calculado

## Valor do NFAI em oceano sem algas (observado no proprio produto)
NFAI_SEM_ALGA = -0.5

log = logging.getLogger("sargaco")


# -----------------------------------------------------------------------------
# 1. Download do recorte
# -----------------------------------------------------------------------------
def baixar(dataset_id: str, inicio: datetime, fim: datetime, pasta: Path, nome: str) -> Path:
    """Baixa o recorte de Cabo Verde em NetCDF. Retorna o caminho do arquivo."""
    import copernicusmarine  # importado aqui para o --so-processar funcionar sem o toolbox

    pasta.mkdir(parents=True, exist_ok=True)
    destino = pasta / nome
    ## Apaga o arquivo do dia, se existir: evita o toolbox criar "nome_(1).nc"
    if destino.exists():
        destino.unlink()

    ## O dado NRT chega com atraso: descobre o ultimo dia que o dataset ja tem
    ## (so le as datas, sem baixar os mapas) e ajusta o periodo para terminar nele
    meta = copernicusmarine.open_dataset(dataset_id=dataset_id, variables=["flag_nfai"], **BBOX)
    ultimo = pd.Timestamp(meta.time.values.max()).tz_localize("UTC").to_pydatetime()
    meta.close()
    if fim > ultimo:
        n_dias = (fim - inicio).days
        fim = ultimo
        inicio = ultimo - timedelta(days=n_dias)
        log.info("Dado mais recente disponivel: %s (o periodo foi ajustado)", ultimo.date())

    log.info("Baixando %s de %s a %s", dataset_id, inicio.date(), fim.date())
    copernicusmarine.subset(
        dataset_id=dataset_id,
        variables=VARIAVEIS,
        start_datetime=inicio.strftime("%Y-%m-%dT00:00:00"),
        end_datetime=fim.strftime("%Y-%m-%dT23:59:59"),
        output_filename=nome,
        output_directory=str(pasta),
        **BBOX,
    )
    if not destino.exists():
        raise FileNotFoundError(f"O download terminou, mas {destino} nao foi criado.")
    log.info("Arquivo salvo: %s (%.1f MB)", destino, destino.stat().st_size / 1e6)
    return destino


# -----------------------------------------------------------------------------
# 2. Metricas por dia
# -----------------------------------------------------------------------------
def area_pixel_km2(lat: xr.DataArray, dlat: float, dlon: float) -> xr.DataArray:
    """Area aproximada de cada pixel (km2): encolhe com o cosseno da latitude."""
    return (dlat * 111.32) * (dlon * 111.32 * np.cos(np.deg2rad(lat)))


def calcular_metricas(arquivo: Path, dataset_nome: str) -> pd.DataFrame:
    """Uma linha por dia com as metricas do recorte inteiro."""
    ## nfai: decodificado (escala 0,0001 aplicada; 32767 vira NaN)
    ds = xr.open_dataset(arquivo)
    ## flag: lida crua, sem mascara, para nao confundir 32767 (observacao valida) com NaN
    flag = xr.open_dataset(arquivo, mask_and_scale=False)["flag_nfai"]
    nfai = ds["nfai"]

    dlat = float(abs(ds.latitude.diff("latitude").median()))
    dlon = float(abs(ds.longitude.diff("longitude").median()))
    area = area_pixel_km2(ds.latitude, dlat, dlon).broadcast_like(nfai.isel(time=0))

    linhas = []
    for t in ds.time.values:
        f = flag.sel(time=t)
        v = nfai.sel(time=t)

        sem_alga = f == FLAG_SEM_ALGA
        sem_obs = f == FLAG_SEM_OBS
        ## pixel com alga: observacao valida E indice acima do valor de "sem alga"
        alga = (f == FLAG_VALIDO) & v.notnull() & (v > NFAI_SEM_ALGA)
        observado = sem_alga | alga                 # o satelite viu o mar naquele pixel

        n_total = int(f.size)
        n_obs = int(observado.sum())
        n_alga = int(alga.sum())
        v_alga = v.where(alga)

        linhas.append({
            "data": pd.Timestamp(t).strftime("%Y-%m-%d"),
            "dataset": dataset_nome,
            "pixels_total": n_total,
            "pixels_observados": n_obs,
            "pixels_com_alga": n_alga,
            ## % da area OBSERVADA com alga (nuvem/terra fica fora do denominador)
            "pct_area_com_alga": round(100 * n_alga / n_obs, 4) if n_obs else np.nan,
            ## % do recorte sem leitura (nuvem, terra ou sem passagem do satelite)
            ## sem observacao = tudo que nao foi observado (nuvem/terra E dias sem passagem do satelite)
            "pct_sem_observacao": round(100 * (n_total - n_obs) / n_total, 2),
            "area_com_alga_km2": round(float(area.where(alga).sum()), 2),
            "nfai_medio_nas_algas": round(float(v_alga.mean()), 4) if n_alga else np.nan,
            "nfai_maximo": round(float(v_alga.max()), 4) if n_alga else np.nan,
        })
    ds.close()
    return pd.DataFrame(linhas)


# -----------------------------------------------------------------------------
# 3. Gravar no CSV que o painel le (sem duplicar)
# -----------------------------------------------------------------------------
def salvar_csv(novas: pd.DataFrame, csv: Path) -> None:
    if csv.exists():
        antigas = pd.read_csv(csv, dtype={"data": str})
        tudo = pd.concat([antigas, novas], ignore_index=True)
    else:
        tudo = novas
    ## se o mesmo dia/dataset vier de novo (reprocessamento NRT), fica a versao mais nova
    tudo = (tudo.drop_duplicates(subset=["data", "dataset"], keep="last")
                .sort_values(["dataset", "data"]))
    tudo.to_csv(csv, index=False)
    log.info("CSV atualizado: %s (%d linhas)", csv, len(tudo))


# -----------------------------------------------------------------------------
# 4. Pontos com sargaco do ultimo dia (para o mapa do painel)
# -----------------------------------------------------------------------------
def salvar_pontos(arquivo: Path, dataset_nome: str, pasta: Path) -> None:
    """Grava um CSV com cada pixel onde o satelite detectou alga no ultimo dia do arquivo:
    latitude, longitude e o valor exato do NFAI. O painel desenha esses pontos no mapa."""
    ds = xr.open_dataset(arquivo)
    flag = xr.open_dataset(arquivo, mask_and_scale=False)["flag_nfai"]
    t = ds.time.values.max()                                   # ultimo dia disponivel
    f = flag.sel(time=t).transpose("latitude", "longitude").values
    v = ds["nfai"].sel(time=t).transpose("latitude", "longitude").values
    alga = (f == FLAG_VALIDO) & np.isfinite(v) & (v > NFAI_SEM_ALGA)   # mesma regra das metricas
    iy, ix = np.nonzero(alga)                                  # posicoes dos pixels com alga
    pontos = pd.DataFrame({
        "data": pd.Timestamp(t).strftime("%Y-%m-%d"),
        "dataset": dataset_nome,
        "latitude": np.round(ds.latitude.values[iy], 4),
        "longitude": np.round(ds.longitude.values[ix], 4),
        "nfai": np.round(v[iy, ix], 4),
    })
    ds.close()
    destino = pasta / f"sargaco_pontos_{dataset_nome}.csv"
    pontos.to_csv(destino, index=False)                         # substitui o do dia anterior
    log.info("Pontos com alga em %s: %d (salvos em %s)", pontos["data"].iloc[0] if len(pontos) else "-",
             len(pontos), destino)


# -----------------------------------------------------------------------------
# Execucao
def main() -> int:
    ap = argparse.ArgumentParser(description="Sargaco em Cabo Verde a partir do CMEMS")
    ap.add_argument("--dias", type=int, default=7, help="quantos dias para tras (padrao 7)")
    ap.add_argument("--dataset", choices=list(DATASETS), default="diario")
    ap.add_argument("--saida", default="dados_sargaco", help="pasta dos arquivos de saida")
    ap.add_argument("--so-processar", metavar="ARQUIVO_NC",
                    help="nao baixa; so calcula as metricas de um NetCDF ja salvo")
    args = ap.parse_args()

    saida = Path(args.saida).expanduser()
    saida.mkdir(parents=True, exist_ok=True)
    logging.basicConfig(level=logging.INFO, format="%(asctime)s %(levelname)s %(message)s",
                        handlers=[logging.StreamHandler(sys.stdout),
                                  logging.FileHandler(saida / "sargaco_log.txt", encoding="utf-8")])

    if args.so_processar:
        arquivo = Path(args.so_processar)
    else:
        fim = datetime.now(timezone.utc)
        inicio = fim - timedelta(days=args.dias)
        nome = f"sargaco_cv_{args.dataset}_ultimos.nc"   # sempre o mesmo nome: substitui o anterior
        try:
            arquivo = baixar(DATASETS[args.dataset], inicio, fim, saida, nome)
        except Exception as e:  # credencial, rede, dataset sem dados no periodo, etc.
            log.error("Falha no download: %s", e)
            log.error("Confira: (1) 'copernicusmarine login --check-credentials-valid'; "
                      "(2) internet; (3) o ID do dataset com 'copernicusmarine describe'.")
            return 1

    try:
        met = calcular_metricas(arquivo, args.dataset)
        salvar_csv(met, saida / "sargaco_metricas.csv")
        salvar_pontos(arquivo, args.dataset, saida)              # pixels com alga do ultimo dia
        print(met.to_string(index=False))
    except Exception as e:
        log.exception("Falha ao processar %s: %s", arquivo, e)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
