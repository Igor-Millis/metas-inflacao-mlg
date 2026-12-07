"""
Monta um dataset em corte transversal de países para estudar a adoção do regime
de metas de inflação com regressão logística (GLM binomial).

Uma linha por país. Resposta: metas = 1 se o país é classificado como adotante
do regime de metas de inflação (classificação do FMI/AREAER, via Zhang 2025),
0 caso contrário. Preditores: médias do período 1990-1997, ANTES da maioria
das adoções, para reduzir causalidade reversa.

Fontes:
  - Zhang, Z. (2025). Inflation targets, bands, and track records: a dataset of
    inflation targeting countries. Data in Brief 61, 111753.
    Dados: Mendeley Data, doi:10.17632/g9m7rnvtw7.2
  - Banco Mundial, World Development Indicators e Worldwide Governance Indicators (API v2)
  - FMI, Historical Public Debt Database via DataMapper (DEBT1, dívida bruta, % PIB)

Uso:  python build_dataset.py
Saída: metas_inflacao.csv e paises_excluidos.csv (na mesma pasta do script)
"""
from __future__ import annotations

import time
from pathlib import Path

import numpy as np
import pandas as pd
import requests

try:  # usa o repositório de certificados do sistema (resolve erro de SSL no Windows)
    import truststore

    truststore.inject_into_ssl()
except ImportError:
    pass

PASTA = Path(__file__).resolve().parent
BRUTOS = PASTA / "dados_brutos"
PERIODO_PRE = (1990, 1997)   # janela dos preditores
PERIODO_WGI = (1996, 1998)   # governança só existe a partir de 1996

ZHANG_URL = ("https://data.mendeley.com/public-files/datasets/g9m7rnvtw7/files/"
             "84c73903-1d21-42e3-abc1-c86107ca35b8/file_downloaded")
ZHANG_SHA256 = "2f92cff553f6b941826d61cc1fba66abcb984f55a9301cf98c948ac07c1fa837"

# Adotantes classificados pelo FMI mas excluídos da base de Zhang por serem
# economias pequenas (citados na seção de limitações do artigo).
ADOTANTES_PEQUENOS = {"DOM": "Republica Dominicana", "GTM": "Guatemala",
                      "MUS": "Mauricio", "MNG": "Mongolia", "UGA": "Uganda"}

# Países sem política monetária própria: não podem adotar metas -> fora da amostra.
EXCLUIR = {
    "zona do euro": ["AUT", "BEL", "BGR", "CYP", "DEU", "ESP", "EST", "FIN", "FRA", "GRC",
                     "HRV", "IRL", "ITA", "LTU", "LUX", "LVA", "MLT", "NLD", "PRT", "SVK", "SVN"],
    "uniao monetaria (UEMOA/CEMAC/ECCU)": [
        "BEN", "BFA", "CIV", "GNB", "MLI", "NER", "SEN", "TGO",          # UEMOA
        "CMR", "CAF", "TCD", "COG", "GNQ", "GAB",                        # CEMAC
        "ATG", "DMA", "GRD", "KNA", "LCA", "VCT"],                       # ECCU
    "sem moeda propria (dolarizado/euroizado)": [
        "ECU", "SLV", "PAN", "TLS", "XKX", "MNE", "MHL", "FSM", "PLW",
        "KIR", "NRU", "TUV", "SMR", "MCO", "AND", "LIE"],
    "conselho da moeda (currency board)": ["HKG", "BIH", "DJI", "BRN"],
}

ISO_ZHANG_PARA_WB = {"ROM": "ROU"}


# --------------------------------------------------------------------------- download
def http_get(url: str, tries: int = 5, timeout: int = 180) -> requests.Response:
    for i in range(tries):
        try:
            r = requests.get(url, timeout=timeout)
            r.raise_for_status()
            return r
        except requests.RequestException as e:
            if i == tries - 1:
                raise
            print(f"  tentativa {i + 1} falhou ({type(e).__name__}); repetindo...")
            time.sleep(3 * (i + 1))
    raise RuntimeError("unreachable")


def adotantes_zhang() -> pd.DataFrame:
    """Lista de adotantes e ano de início (1º ano com IT = 1) da base de Zhang (2025)."""
    import hashlib

    BRUTOS.mkdir(exist_ok=True)
    arq = BRUTOS / "zhang2025_inflation_targeting.xlsx"
    if not arq.exists():
        conteudo = http_get(ZHANG_URL).content
        if hashlib.sha256(conteudo).hexdigest() != ZHANG_SHA256:
            raise RuntimeError("Arquivo de Zhang (2025) diferente do esperado (hash).")
        arq.write_bytes(conteudo)
    d = pd.read_excel(arq, sheet_name="Data", engine="openpyxl").dropna(subset=["ISO"])
    d = d[d["IT"] == 1]
    out = (d.groupby("ISO")
             .agg(ano_adocao=("year", "min"), ultimo_ano_metas=("year", "max"))
             .reset_index().rename(columns={"ISO": "iso3"}))
    out["iso3"] = out["iso3"].replace(ISO_ZHANG_PARA_WB)
    return out


def wb_indicador(codigo: str, anos: tuple[int, int], fonte: int | None = None) -> pd.Series:
    """Média por país de um indicador do Banco Mundial no intervalo de anos."""
    url = (f"https://api.worldbank.org/v2/country/all/indicator/{codigo}?format=json"
           f"&per_page=20000&date={anos[0]}:{anos[1]}" + (f"&source={fonte}" if fonte else ""))
    dados = http_get(url).json()[1]
    df = pd.DataFrame([{"iso3": x["countryiso3code"], "valor": x["value"]}
                       for x in dados if x["value"] is not None and x["countryiso3code"]])
    return df.groupby("iso3")["valor"].mean()


def wb_paises() -> pd.DataFrame:
    dados = http_get("https://api.worldbank.org/v2/country?format=json&per_page=400").json()[1]
    df = pd.DataFrame([{"iso3": x["id"], "pais": x["name"], "regiao": x["region"]["value"].strip(),
                        "renda_atual": x["incomeLevel"]["value"]} for x in dados])
    return df[df["regiao"] != "Aggregates"].reset_index(drop=True)


def fmi_divida(anos: tuple[int, int]) -> pd.Series:
    """Dívida pública bruta (% PIB) da Historical Public Debt Database do FMI (DEBT1).

    Usa o governo geral quando disponível e o central caso contrário (critério da base).
    A série do WEO (GGXWDG_NGDP) não cobre o Brasil e vários adotantes nos anos 1990.
    """
    j = http_get("https://www.imf.org/external/datamapper/api/v1/DEBT1").json()
    serie = j["values"]["DEBT1"]
    medias = {}
    for iso, valores in serie.items():
        v = [x for a, x in valores.items() if anos[0] <= int(a) <= anos[1] and x is not None]
        if v:
            medias[iso] = float(np.mean(v))
    return pd.Series(medias, name="divida_publica")


# --------------------------------------------------------------------------- main
def main() -> None:
    print("Baixando lista de países (Banco Mundial)...")
    paises = wb_paises()

    print("Baixando classificação de metas (Zhang 2025 / FMI)...")
    adot = adotantes_zhang()

    print("Baixando indicadores do Banco Mundial (1990-1997)...")
    ind = {
        "pib_pc": wb_indicador("NY.GDP.PCAP.KD", PERIODO_PRE),          # US$ constantes de 2015
        "inflacao_ipc": wb_indicador("FP.CPI.TOTL.ZG", PERIODO_PRE),
        "inflacao_deflator": wb_indicador("NY.GDP.DEFL.KD.ZG", PERIODO_PRE),
        "abertura": wb_indicador("NE.TRD.GNFS.ZS", PERIODO_PRE),
        # crédito bancário ao setor privado (cobertura muito maior que FS.AST.PRVT.GD.ZS)
        "credito_privado": wb_indicador("FD.AST.PRVT.GD.ZS", PERIODO_PRE),
        "populacao": wb_indicador("SP.POP.TOTL", PERIODO_PRE),
        "governanca": wb_indicador("GOV_WGI_GE.EST", PERIODO_WGI, fonte=3),
    }
    print("Baixando dívida pública (FMI)...")
    ind["divida_publica"] = fmi_divida(PERIODO_PRE)

    df = paises.copy()
    for nome, s in ind.items():
        df[nome] = df["iso3"].map(s)

    # Resposta
    df = df.merge(adot, on="iso3", how="left")
    df["metas"] = df["ano_adocao"].notna().astype(int)
    df["fonte_classificacao"] = np.where(df["metas"] == 1, "Zhang (2025)", "")
    peq = df["iso3"].isin(ADOTANTES_PEQUENOS)
    df.loc[peq, "metas"] = 1
    df.loc[peq, "fonte_classificacao"] = "Zhang (2025), economia pequena fora da base"
    faltando = set(adot["iso3"]) - set(df["iso3"])
    if faltando:
        raise RuntimeError(f"Adotantes sem correspondência no Banco Mundial: {faltando}")

    # Inflação: IPC; onde não houver, deflator do PIB
    df["inflacao_fonte"] = np.where(df["inflacao_ipc"].notna(), "IPC",
                                    np.where(df["inflacao_deflator"].notna(), "deflator", ""))
    df["inflacao_media"] = df["inflacao_ipc"].fillna(df["inflacao_deflator"])
    df = df.drop(columns=["inflacao_ipc", "inflacao_deflator"])

    # Transformações usuais (variáveis muito assimétricas)
    df["log_pib_pc"] = np.log(df["pib_pc"])
    df["log_populacao"] = np.log(df["populacao"])
    # log(1 + pi): comprime hiperinflações (ex.: Brasil 1990-94); válido para pi > -100%
    df["log_inflacao"] = np.log1p(df["inflacao_media"] / 100)

    # Marcadores úteis para a análise
    df["adotou_ate_1997"] = (df["ano_adocao"] <= 1997).astype(int)   # preditores pós-adoção
    df["pequeno_pop_1mi"] = (df["populacao"] < 1e6).astype(int)
    df["caso_fronteira"] = df["iso3"].map({
        "USA": "Fed tem meta de 2% desde 2012, mas o FMI nao o classifica como metas",
        "ARG": "Adotou metas em 2016 e abandonou em 2018; FMI nao classifica",
        "UKR": "Suspendeu metas em 2022 (guerra); classificado como adotante 2016-2021",
    }).fillna("")

    # Exclusões
    motivo = {iso: m for m, lista in EXCLUIR.items() for iso in lista}
    df["motivo_exclusao"] = df["iso3"].map(motivo)
    excl = df[df["motivo_exclusao"].notna()][["iso3", "pais", "regiao", "motivo_exclusao"]]
    df = df[df["motivo_exclusao"].isna()].drop(columns="motivo_exclusao")

    colunas = ["iso3", "pais", "regiao", "renda_atual", "metas", "ano_adocao", "ultimo_ano_metas",
               "fonte_classificacao", "adotou_ate_1997", "caso_fronteira",
               "log_pib_pc", "log_inflacao", "abertura", "credito_privado", "divida_publica",
               "governanca", "log_populacao",
               "pib_pc", "inflacao_media", "inflacao_fonte", "populacao", "pequeno_pop_1mi"]
    df = df[colunas].sort_values("pais").reset_index(drop=True)
    num = df.select_dtypes("number").columns
    df[num] = df[num].round(4)

    df.to_csv(PASTA / "metas_inflacao.csv", index=False)
    excl.sort_values(["motivo_exclusao", "pais"]).to_csv(PASTA / "paises_excluidos.csv", index=False)

    base = ["log_pib_pc", "log_inflacao", "abertura", "credito_privado", "divida_publica", "governanca"]
    completos = df.dropna(subset=base)
    print(f"\nOK: {len(df)} países ({df['metas'].sum()} adotantes); {len(excl)} excluídos.")
    print(f"Com todos os preditores: {len(completos)} países ({completos['metas'].sum()} adotantes).")


if __name__ == "__main__":
    main()
