"""Captura del SIGEP público: Tomo II, "Flujo Financiero Institucional" de cada entidad, PGE 2026 y 2027.

Es el único reporte del SIGEP público que da el presupuesto de gasto de cada entidad del proyecto 2027 (municipios
incluidos). Los reportes "Categorías Programáticas x Grupo de Gasto" y el Tomo I por institución salen en cero (comprobado
el 10-12-2026), y los reportes "GAM por Departamento" dan "No se pudo generar el reporte".

Cómo se hace la captura: Chrome real (channel "chrome") con un perfil nuevo y temporal, sin cabeceras propias y con
pausas de 2 a 3,5 s entre acciones. No se envía ningún nombre, correo ni dirección de personas ni de organizaciones. Se
puede reanudar: salta los PDF que ya existen.

Requisitos: Python 3.10 o más, Google Chrome y Playwright (`pip install playwright`; no hace falta `playwright install`,
porque usa el Chrome instalado).

Uso, desde la raíz del repositorio:
    python captura/sigep_tomo2.py entidades 2027
    python captura/sigep_tomo2.py flujos 2027 [--parte 1/3] [códigos...]
    python captura/sigep_tomo2.py cerrar 2027

`entidades` escribe datos/crudo/sigep_pgeAAAA/tomo2/entidades.json (código, nombre, nivel institucional).
`flujos` baja tomo2/flujo_<código>.pdf de todas las entidades de esa lista (o de los códigos dados) y escribe fuentes.csv
y SHA256SUMS en la misma carpeta. Con `--parte i/n`, cada proceso (un Chrome) baja una de cada n entidades y anota en
fuentes_parte<i>.csv; `cerrar` los junta. Se probó con 3 navegadores por año (unas 0,2 peticiones por segundo cada uno).

Los PDF que ya trae el repositorio se bajaron el 10-12-2026 con este script. Si se vuelven a bajar, los sha256 de
datos/crudo/fuentes.csv pueden no coincidir (el PDF lo genera el navegador y trae su fecha de generación).
"""
import csv
import hashlib
import json
import random
import re
import sys
import tempfile
import time
from datetime import date
from pathlib import Path

from playwright.sync_api import TimeoutError as PWTimeout
from playwright.sync_api import sync_playwright

RAIZ = Path(__file__).resolve().parent.parent
URL = "https://sigep.gob.bo/sigep_publico/faces/SFprRepPub?gestion={}"
LOV_TIPO = '[id="pt1:nivunoId::lovIconId"]'
LOV_ENT = '[id="pt1:entidadtomoiiId::lovIconId"]'
CAMPO_COD = '[id="pt1:entidadtomoiiId_afrLovInternalQueryId:val00::content"]'
CAMPO_DESC = '[id="pt1:entidadtomoiiId_afrLovInternalQueryId:val10::content"]'
VALOR_ENT = '[id="pt1:entidadtomoiiId::content"]'


def pausa(a=2.0, b=3.5):
    time.sleep(random.uniform(a, b))


def carpeta(anio):
    d = RAIZ / "datos" / "crudo" / f"sigep_pge{anio}" / "tomo2"
    d.mkdir(parents=True, exist_ok=True)
    return d


def abrir(pw):
    perfil = tempfile.mkdtemp(prefix="perfil-sigep-")
    ctx = pw.chromium.launch_persistent_context(
        perfil, headless=False, accept_downloads=True, channel="chrome",
        ignore_default_args=["--enable-automation"],
        args=["--disable-blink-features=AutomationControlled", "--disable-backgrounding-occluded-windows",
              "--disable-renderer-backgrounding", "--disable-background-timer-throttling",
              "--window-position=-2400,-2400"])
    return ctx, (ctx.pages[0] if ctx.pages else ctx.new_page())


def preparar(page, anio):
    """Deja la página en TOMO II → Flujo Financiero Institucional."""
    page.goto(URL.format(anio), wait_until="domcontentloaded")
    pausa()
    page.select_option("select", "1")
    pausa(3, 4)
    page.locator(LOV_TIPO).click()
    pausa(3, 4)
    page.get_by_text("Flujo Financiero Institucional", exact=True).last.click()
    pausa(0.6, 1)
    page.get_by_role("button", name="Aceptar").last.click()
    pausa(3, 4)


def filas_lov(page):
    """Filas visibles del diálogo de entidades: [nivel, código, descripción]."""
    return page.evaluate("""() => {
      const out = [];
      document.querySelectorAll('table tr').forEach(tr => {
        const td = [...tr.querySelectorAll('td')].map(x => x.innerText.trim());
        if (td.length === 3 && /^\\d+$/.test(td[1])) out.push(td);
      });
      return out;
    }""")


def entidades(anio):
    with sync_playwright() as pw:
        ctx, page = abrir(pw)
        preparar(page, anio)
        page.locator(LOV_ENT).click()
        pausa(3, 4)
        vistas = {}
        # El diálogo trae las filas por tandas al desplazar la tabla: se baja hasta que no aparezcan nuevas.
        quietas = 0
        while quietas < 4:
            antes = len(vistas)
            for niv, cod, desc in filas_lov(page):
                vistas[int(cod)] = {"codigo": int(cod), "nombre": desc, "nivel": niv}
            # ADF solo pide la tanda siguiente con un desplazamiento "de verdad": rueda del mouse sobre la tabla.
            caja = page.locator('div[id$="::db"]').last.bounding_box()
            if caja:
                page.mouse.move(caja["x"] + caja["width"] / 2, caja["y"] + caja["height"] / 2)
                for _ in range(6):
                    page.mouse.wheel(0, 600)
                    time.sleep(0.3)
            pausa(1.5, 2.5)
            quietas = quietas + 1 if len(vistas) == antes else 0
        ctx.close()
    lista = sorted(vistas.values(), key=lambda e: e["codigo"])
    salida = carpeta(anio) / "entidades.json"
    salida.write_text(json.dumps(lista, ensure_ascii=False, indent=1) + "\n")
    print(f"{salida.relative_to(RAIZ)}: {len(lista)} entidades")


def flujos(anio, codigos=None, parte=(1, 1)):
    """`parte` = (i, n): este proceso baja una de cada n entidades (para correr n navegadores en paralelo)."""
    d = carpeta(anio)
    if not codigos:
        codigos = [e["codigo"] for e in json.loads((d / "entidades.json").read_text())]
    i_parte, n_partes = parte
    codigos = [c for k, c in enumerate(codigos) if k % n_partes == i_parte - 1]
    pendientes = [c for c in codigos if not (d / f"flujo_{c}.pdf").exists()]
    print(f"{anio} parte {i_parte}/{n_partes}: {len(pendientes)} pendientes de {len(codigos)}", flush=True)
    fuentes = d / ("fuentes.csv" if n_partes == 1 else f"fuentes_parte{i_parte}.csv")
    nuevo = not fuentes.exists()
    with sync_playwright() as pw, open(fuentes, "a", newline="") as fh:
        w = csv.writer(fh)
        if nuevo:
            w.writerow(["archivo", "url", "fecha_captura", "descripcion", "sha256"])
        ctx, page = abrir(pw)
        preparar(page, anio)
        fallos = 0
        for i, cod in enumerate(pendientes, 1):
            if (d / f"flujo_{cod}.pdf").exists():   # lo bajó otro proceso mientras tanto
                continue
            try:
                page.locator(LOV_ENT).click()
                pausa(2, 3)
                page.locator(CAMPO_DESC).fill("")
                page.locator(CAMPO_COD).fill(str(cod))
                page.get_by_role("button", name="Buscar").last.click()
                pausa(2, 3)
                # La celda cuyo texto es exactamente el código (la tabla del diálogo va anidada en otras tablas).
                celda = page.locator('td[role="gridcell"][id^="pt1:entidadtomoiiId_afrLovInternalTableId:"][id$=":col1"]',
                                     has_text=re.compile(rf"^\s*{cod}\s*$")).last
                nombre = celda.evaluate("td => td.nextElementSibling ? td.nextElementSibling.innerText.trim() : ''")
                celda.click()
                pausa(0.5, 1)
                page.get_by_role("button", name="Aceptar").last.click()
                pausa(2, 3)
                assert page.locator(VALOR_ENT).input_value().strip() == str(cod), "no quedó elegida la entidad"
                with page.expect_download(timeout=120000) as dl:
                    page.get_by_role("button", name="Generar Reporte").click()
                pdf = d / f"flujo_{cod}.pdf"
                dl.value.save_as(pdf)
                sha = hashlib.sha256(pdf.read_bytes()).hexdigest()
                w.writerow([pdf.name, URL.format(anio) + f" (Tomo II > Flujo Financiero Institucional > entidad {cod}; "
                            "PDF generado en el navegador)", date.today().isoformat(),
                            f"SIGEP público, PGE {anio}: flujo financiero institucional de {nombre}", sha])
                fh.flush()
                print(f"[{i}/{len(pendientes)}] {cod} {nombre[:50]} {pdf.stat().st_size // 1024} KB", flush=True)
                fallos = 0
            except (PWTimeout, AssertionError, Exception) as e:  # una entidad que falla no detiene la corrida
                fallos += 1
                print(f"[{i}/{len(pendientes)}] {cod} FALLÓ: {type(e).__name__}: {str(e)[:120]}", flush=True)
                if fallos >= 5:
                    print("Cinco fallos seguidos: paro para no insistir.")
                    break
                preparar(page, anio)
            pausa()
        ctx.close()
    cerrar(anio)


def cerrar(anio):
    """Junta los fuentes_parteN.csv en fuentes.csv (una fila por archivo, la más reciente) y rehace SHA256SUMS."""
    d = carpeta(anio)
    filas = {}
    for f in sorted(d.glob("fuentes*.csv")):
        for r in csv.DictReader(open(f)):
            filas[r["archivo"]] = r
    with open(d / "fuentes.csv", "w", newline="") as fh:
        w = csv.DictWriter(fh, ["archivo", "url", "fecha_captura", "descripcion", "sha256"])
        w.writeheader()
        for k in sorted(filas, key=lambda a: int("".join(ch for ch in a if ch.isdigit()) or 0)):
            w.writerow(filas[k])
    for f in d.glob("fuentes_parte*.csv"):
        f.unlink()
    sumas = [f"{hashlib.sha256(p.read_bytes()).hexdigest()}  {p.name}" for p in sorted(d.glob("flujo_*.pdf"))]
    (d / "SHA256SUMS").write_text("\n".join(sumas) + "\n")
    print(f"{anio}: {len(sumas)} flujos, {len(filas)} filas en fuentes.csv")


if __name__ == "__main__":
    accion, anio = sys.argv[1], int(sys.argv[2])
    if accion == "entidades":
        entidades(anio)
    elif accion == "flujos":
        resto = sys.argv[3:]
        parte = (1, 1)
        if resto and resto[0] == "--parte":
            parte = tuple(int(x) for x in resto[1].split("/"))
            resto = resto[2:]
        flujos(anio, [int(c) for c in resto] or None, parte)
    elif accion == "cerrar":
        cerrar(anio)
    else:
        sys.exit(__doc__)
