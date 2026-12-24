"""Descarga agregada de la lista de espera para el observatorio, desde el Visor Ciudadano público del MINSAL (Power BI).

Uso (desde la raíz del repositorio):  python pipeline/lista_espera/descargar_lista_espera.py [--desde 2023-jun] [--hasta 2026-dic]
Solo biblioteca estándar. Pide únicamente agregados: nunca RUN ni registros individuales.
Adaptado de los descargadores del estudio de clínicas dentales (consultas) y del de dotación CMF (cirugías).

Deja en data-small/lista_espera/ dos archivos, que se suben desde el panel (Cargar datos) o se registran en config/sources.yml:
  consultas_{desde}_{hasta}.csv  consultas nuevas por mes, Servicio de Salud y especialidad
  cirugias_{desde}_{hasta}.csv   cirugías por mes, Servicio de Salud y prestación (códigos de dictionaries/prestaciones_lista_espera.csv)

Se omite el último mes del visor, porque está incompleto (--incluir-ultimo para traerlo). Antes de guardar cirugías comprueba
el corte de septiembre de 2026 contra el total ya publicado (56.925, sin biopsias de piel): si no coincide, avisa y no guarda.
"""
import csv, json, re, sys, time, urllib.request
from pathlib import Path

API = 'https://wabi-south-central-us-e-primary-api.analysis.windows.net/public/reports/querydata?synchronous=true'
RESOURCE_KEY = '6fc5494d-b9dd-4832-a3e6-916364bc809e'
MODEL_ID = 1192588
DATASET_ID = '6b8a5c7c-b63f-4748-a0bf-f938ef05f577'
REPORT_ID = 'f43fdc08-712e-4942-99cd-25cfe3ebddcd'
MESES = ['ene', 'feb', 'mar', 'abr', 'may', 'jun', 'jul', 'ago', 'sept', 'oct', 'nov', 'dic']
RAIZ = Path(__file__).resolve().parents[2]
OUT = RAIZ / 'data-small' / 'lista_espera'
ESPECIALIDADES = ['CIRUGÍA Y TRAUMATOLOGÍA BUCO MAXILOFACIAL', 'CIRUGÍA BUCAL', 'PATOLOGÍA ORAL',
                  'TRASTORNOS TEMPOROMANDIBULARES Y DOLOR OROFACIAL']
CONTROL = ('2026-sept', 56925)

args = sys.argv[1:]
opt = lambda k, d: args[args.index(k) + 1] if k in args else d
DESDE, HASTA = opt('--desde', '2023-jun'), opt('--hasta', None)
INCLUIR_ULTIMO = '--incluir-ultimo' in args


def lit(v): return {'Literal': {'Value': f"'{v}'"}}
def col(src, p): return {'Column': {'Expression': {'SourceRef': {'Source': src}}, 'Property': p}}
def mea(src, p): return {'Measure': {'Expression': {'SourceRef': {'Source': src}}, 'Property': p}}
def cond_in(expr, vals): return {'Condition': {'In': {'Expressions': [expr], 'Values': [[lit(v)] for v in vals]}}}
ODONTO = cond_in(col('f', 'tipo_atencion'), ['Odontológica'])
G5 = cond_in(col('f', 'estado_corte'), ['G5'])
IQ = cond_in(col('f', 'tipo_atencion_2'), ['IQ'])


def post(q, n_select):
    body = {'version': '1.0.0', 'queries': [{'Query': {'Commands': [{'SemanticQueryDataShapeCommand': {
        'Query': q, 'Binding': {'Primary': {'Groupings': [{'Projections': list(range(n_select))}]},
                                'DataReduction': {'DataVolume': 4, 'Primary': {'Window': {'Count': 30000}}}, 'Version': 1},
        'ExecutionMetricsKind': 1}}]}, 'QueryId': '',
        'ApplicationContext': {'DatasetId': DATASET_ID, 'Sources': [{'ReportId': REPORT_ID}]}}],
        'cancelQueries': [], 'modelId': MODEL_ID}
    req = urllib.request.Request(API, data=json.dumps(body).encode(), method='POST', headers={
        'Content-Type': 'application/json;charset=UTF-8', 'X-PowerBI-ResourceKey': RESOURCE_KEY,
        'Origin': 'https://app.powerbi.com', 'Referer': 'https://app.powerbi.com/', 'User-Agent': 'Mozilla/5.0'})
    for intento in range(4):
        try:
            with urllib.request.urlopen(req, timeout=180) as r:
                return json.load(r)
        except Exception as e:
            print('   reintento', intento + 1, e); time.sleep(5 * (intento + 1))
    raise RuntimeError('falló la consulta')


def numero(v):
    """Power BI devuelve números como texto con sufijo de tipo ('495L', '70.5D', '0.36')."""
    if isinstance(v, str):
        s = v[:-1] if v[-1:] in 'LDM' else v
        try: return float(s) if ('.' in s or 'E' in s.upper()) else int(s)
        except ValueError: return v
    return v


def decodificar_dsr(res):
    """Decodifica el formato comprimido DSR de Power BI (repeticiones 'R', nulos 'Ø', diccionarios 'D')."""
    data = res['results'][0]['result']['data']
    ds = data['dsr'].get('DS')
    if ds is None:
        err = data['dsr'].get('DataShapes', [{}])[0].get('odata.error', data['dsr'])
        raise RuntimeError(f'Error de la API: {json.dumps(err, ensure_ascii=False)[:500]}')
    dsr = ds[0]
    if dsr.get('IC') is False or 'PH' not in dsr: return []
    dicts = dsr.get('ValueDicts', {})
    filas, prev, esquema = [], None, None
    for ph in dsr['PH']:
        for k, rows in ph.items():
            for row in rows:
                if 'S' in row: esquema = row['S']
                vals = list(row.get('C', [])); rep = row.get('R', 0); nul = row.get('Ø', 0)
                out = []
                for i, s in enumerate(esquema):
                    if s['N'] in row: v = row[s['N']]   # fila única: valor con nombre propio ('M0': ...)
                    elif rep >> i & 1: v = prev[i]
                    elif nul >> i & 1: v = None
                    else:
                        v = vals.pop(0) if vals else None
                        if "DN" in s and isinstance(v, int): v = dicts[s["DN"]][v]
                    out.append(v)
                prev = out; filas.append(out)
    orden = [s['N'] for s in esquema] if esquema else []
    desc = {d['Value']: d['Name'] for d in data['descriptor']['Select']}
    cols = [desc.get(n, n) for n in orden]
    return [dict(zip(cols, f)) for f in filas]


def clave_mes(m):
    a, mm = m.split('-'); mm = 'sept' if mm == 'sep' else mm
    return int(a), MESES.index(mm) + 1


def consulta(grupos, medidas, filtros):
    """grupos: lista de (alias, entidad, propiedad). Devuelve lista de dicts."""
    frm = [{'Name': 'f', 'Entity': 'FACT_LE', 'Type': 0}, {'Name': 'c', 'Entity': 'Calendario', 'Type': 0},
           {'Name': 's', 'Entity': 'DIM_ESPECIALIDAD', 'Type': 0}]
    frm += [{'Name': a, 'Entity': e, 'Type': 0} for a, e in {a: e for a, e, _ in grupos if a != 's'}.items()]
    select = [{**col(a, p), 'Name': f'{e}.{p}'} for a, e, p in grupos] + [{**mea('f', m), 'Name': f'FACT_LE.{m}'} for m in medidas]
    filas = decodificar_dsr(post({'Version': 2, 'From': frm, 'Select': select, 'Where': filtros}, len(select)))
    if len(filas) >= 30000: raise RuntimeError('La respuesta llegó al límite de filas: hay que dividir la consulta')
    return [{k.split('.', 1)[1]: v for k, v in r.items()} for r in filas]


def mes_f(m): return cond_in(col('c', 'fecha_seleccion'), [m])


def meses():
    q = {'Version': 2, 'From': [{'Name': 'f', 'Entity': 'FACT_LE', 'Type': 0}, {'Name': 'c', 'Entity': 'Calendario', 'Type': 0}],
         'Select': [{**col('c', 'fecha_seleccion'), 'Name': 'mes'}, {**mea('f', 'casos_espera'), 'Name': 'n'}], 'Where': [ODONTO]}
    disp = sorted((r['mes'] for r in decodificar_dsr(post(q, 2)) if r['mes'] and r['n']), key=clave_mes)
    if not INCLUIR_ULTIMO and not HASTA: disp = disp[:-1]
    lo = clave_mes(DESDE); hi = clave_mes(HASTA) if HASTA else (9999, 12)
    return [m for m in disp if lo <= clave_mes(m) <= hi]


SS = ('d', 'DIM_ESTABLECIMIENTO', 'ssnombre')
ESP = ('s', 'DIM_ESPECIALIDAD', 'glosa_especialidad_origen')
PRE = ('p', 'DIM_PRESTACION', 'prestacion_cod')


def fila_consultas(mes):
    esp = cond_in(col('s', 'glosa_especialidad_origen'), ESPECIALIDADES)
    med = ['casos_espera', 'm_mediana_espera', 'm_perc75_espera', 'm_perc90_espera', 'm_prom_espera', '%_espera_mayor_12']
    out = []
    for grupos in ([ESP], [SS, ESP]):
        clave = lambda r: (r.get('ssnombre', 'Nacional'), r['glosa_especialidad_origen'])
        stock = {clave(r): r for r in consulta(grupos, med, [mes_f(mes), ODONTO, esp, G5])}
        flujo = {clave(r): r for r in consulta(grupos, ['m_ingresos'], [mes_f(mes), ODONTO, esp])}
        for k in sorted(set(stock) | set(flujo), key=str):
            s = {c: numero(v) for c, v in stock.get(k, {}).items()}
            out.append(dict(mes_corte=mes, servicio_salud=k[0], especialidad=k[1], casos=s.get('casos_espera'),
                            ingresos=numero(flujo.get(k, {}).get('m_ingresos')), mediana_dias=s.get('m_mediana_espera'),
                            p75_dias=s.get('m_perc75_espera'), p90_dias=s.get('m_perc90_espera'),
                            promedio_dias=s.get('m_prom_espera'), prop_mayor_12m=s.get('%_espera_mayor_12')))
    return out


def codigo(v):
    n = re.sub(r'\D', '', str(numero(v))).zfill(7)   # 1302022 -> 13-02-022
    return f'{n[:2]}-{n[2:4]}-{n[4:]}'


def fila_cirugias(mes, codigos):
    out = []
    for grupos in ([PRE], [SS, PRE]):
        for r in consulta(grupos, ['casos_espera', 'm_mediana_espera', 'm_perc75_espera'], [mes_f(mes), IQ, G5]):
            if r.get('prestacion_cod') is None or codigo(r['prestacion_cod']) not in codigos or not numero(r['casos_espera']): continue
            out.append(dict(mes_corte=mes, servicio_salud=r.get('ssnombre', 'Nacional'), codigo=codigo(r['prestacion_cod']),
                            casos=numero(r['casos_espera']), mediana_dias=numero(r['m_mediana_espera']), p25_dias=None,
                            p75_dias=numero(r['m_perc75_espera'])))
    return out


def guardar(nombre, filas, lista):
    if not filas: print(nombre, 'sin datos'); return
    iso = lambda m: '%d-%02d' % clave_mes(m)
    f = OUT / f'{nombre}_{iso(lista[0])}_{iso(lista[-1])}.csv'
    with open(f, 'w', newline='', encoding='utf-8') as h:
        w = csv.DictWriter(h, fieldnames=list(filas[0])); w.writeheader(); w.writerows(filas)
    print('Guardado', f, len(filas), 'filas')


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    with open(RAIZ / 'dictionaries' / 'prestaciones_lista_espera.csv', encoding='utf-8') as h:
        codigos = {r['codigo'] for r in csv.DictReader(h)}
    control = sum(r['casos'] for r in fila_cirugias(CONTROL[0], codigos) if r['servicio_salud'] == 'Nacional')
    ok = control == CONTROL[1]
    print(f'Control de cirugías, {CONTROL[0]}: {control} (publicado {CONTROL[1]}):', 'coincide' if ok else 'NO coincide, no se guardan cirugías')
    lista = meses(); con, cir = [], []
    print('Meses:', len(lista), lista[0], 'a', lista[-1])
    for m in lista:
        con += fila_consultas(m)
        if ok: cir += fila_cirugias(m, codigos)
        print(m, 'listo'); time.sleep(0.5)
    guardar('consultas', con, lista); guardar('cirugias', cir, lista)


if __name__ == '__main__':
    main()
