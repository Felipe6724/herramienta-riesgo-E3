"""Arma memo_E3.html a partir de la plantilla y de las salidas de la herramienta.

Uso: python3 armar_memo_E3.py <carpeta_salida_de_la_herramienta>

Cada número del memo es un marcador {{METRICA|formato}} que se reemplaza por el valor
que escribió herramienta_E3.R en sus CSV (trazabilidad: ningún número se escribe a mano).
Formatos (abs delante = valor absoluto): pct1, pct2, pct3 (porcentaje con 1-3 decimales), n0, n1, n2, n3 (número), mm (millones USD).
Los valores del backtest por modelo se piden como BT_<modelo>_<columna>, p. ej. BT_normal_p_cc.
"""
import csv
import re
import sys
from pathlib import Path

salida = Path(sys.argv[1])
aqui = Path(__file__).resolve().parent
valores = {}
for archivo, k, v in [("resultados_E3.csv", "metrica", "valor"), ("riesgo_D4.csv", "metrica", "valor"),
                      ("resultados_D5.csv", "metrica", "valor"), ("resultados_D6.csv", "metrica", "valor"),
                      ("cifras_memo_E3.csv", "cifra", "valor"), ("calidad_datos_E3.csv", "indicador", "valor")]:
    with open(salida / archivo, encoding="utf-8") as f:
        for fila in csv.DictReader(f):
            valores[fila[k]] = fila[v]
with open(salida / "backtest_modelos_D4.csv", encoding="utf-8") as f:
    for fila in csv.DictReader(f):
        for c, v in fila.items():
            if c != "modelo":
                valores[f"BT_{fila['modelo']}_{c}"] = v


def miles(s):
    return s.replace(",", "X").replace(".", ",").replace("X", ".")


def fmt(clave, forma):
    x = valores[clave]
    if not forma:
        return x
    x = float(x)
    if forma.startswith("abs"):
        x, forma = abs(x), forma[3:]
    if forma.startswith("pct"):
        return miles(f"{100 * x:,.{int(forma[3:])}f}") + "%"
    if forma.startswith("n"):
        return miles(f"{x:,.{int(forma[1:])}f}")
    if forma == "mm":
        return miles(f"{x:,.2f}")
    raise ValueError(forma)


usadas = []


def reemplazar(m):
    clave, _, forma = m.group(1).partition("|")
    usadas.append(clave)
    return fmt(clave, forma)


html = re.sub(r"\{\{([A-Za-z0-9_]+(?:\|[a-z0-9]+)?)\}\}", reemplazar,
              (aqui / "memo_E3_plantilla.html").read_text(encoding="utf-8"))
(aqui / "memo_E3.html").write_text(html, encoding="utf-8")
with open(aqui / "trazabilidad_memo_E3.csv", "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    w.writerow(["cifra", "valor_en_la_salida"])
    for c in dict.fromkeys(usadas):
        w.writerow([c, valores[c]])
print(f"memo_E3.html armado con {len(usadas)} cifras ({len(set(usadas))} distintas)")
