# Herramienta de riesgo de cartera — FIN443 E3 (Parte B)

**Autora:** Victoria Chantrill · Magíster en Finanzas UAI · Programación en Finanzas (FIN443), diciembre 2026

Un solo comando toma los archivos crudos de un mercado (dos bolsas, tipo de cambio, eventos corporativos,
salidas de bolsa, curva de tasas, bonos y letra del Tesoro), arma la cartera de un RUT y entrega la evidencia
para el comité de inversiones.

## 1. Qué preguntas responde

| Pregunta del comité | Pieza | Métricas principales |
|---|---|---|
| ¿Cuánto puede perder la cartera en un día? ¿Qué modelo de VaR aguanta el *backtest*? | D4 | VaR y ES (histórico y normal), incumplimientos, Kupiec, Christoffersen, beta |
| ¿Cuánto cuesta proteger la cartera con una *put* o un *collar*? | D5 | tasa r de la curva NSS, q, σ, *put* Black–Scholes, delta, *strike* del *collar* |
| ¿Cuánto pierde la cartera de bonos si suben las tasas? | D5 | valor, duración modificada, convexidad, cambio con +100 pb |
| ¿El retorno es habilidad o suerte? | D6 | t clásico y Newey–West del exceso, alfa anual y su t Newey–West |
| ¿Qué modelo de volatilidad pronostica mejor fuera de muestra? | D6 | GARCH(1,1) estimado, QLIKE de histórica, RiskMetrics y GARCH |

Recorrido: **datos crudos → retornos → riesgo → cobertura y tasas → habilidad**.

## 2. Qué necesita instalar

- **R ≥ 4.0** (probado con R 4.3.3 en Linux; en Mac con RStudio). Descarga: <https://cran.r-project.org>.
- **Ningún paquete**: solo R base (`stats`, `utils`). No hay que instalar nada más.
- (Opcional, solo para la verificación) Python 3 con `pandas`, `numpy`, `scipy`, `statsmodels` y `python-dateutil`.

## 3. Comando exacto

Desde la carpeta del repositorio (donde está `herramienta_E3.R`):

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo (los datos en una carpeta `base_E3` al lado del repositorio):

```
Rscript herramienta_E3.R ../base_E3 21364991-4 salida
```

- `<RUT>` puede ir con o sin puntos (`21.364.991-4` también funciona); debe estar en `carteras_E3.csv`.
- Si la carpeta de salida no existe, se crea. La carpeta de datos **no se modifica**.
- Tarda unos 5 segundos con la base del examen (el límite es 30 minutos).
- En RStudio: abra una Terminal (no la Consola) en la carpeta del repositorio y pegue el comando.

## 4. Dónde poner los datos y qué produce

`<carpeta_datos>` debe contener los 13 archivos de la base (los datos **no** están en este repositorio):
`maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`,
`salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`,
`tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`.

Archivos que escribe en `<carpeta_salida>`:

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | **La entrega**: `metrica,valor`, las 30 métricas de `metricas_E3.csv` en orden, punto decimal, fracciones |
| `detalle_D4_riesgo.csv` | Las 31 métricas del D4 (incluye RiskMetrics, GARCH, FHS y Z2) |
| `detalle_D5.csv` | Las 35 métricas del D5 (curva, binomial, Monte Carlo, griegas, DV01…) |
| `detalle_D6.csv` | Las 25 métricas del D6 (beta, log-verosimilitudes, Kupiec fuera de muestra…) |
| `backtest_D4.csv` | El VaR de cada modelo y los incumplimientos, día a día |
| `calidad_datos.csv` | Conteos de los problemas de los datos (duplicados, días sin tipo de cambio, tasas en %, etc.) |
| `series_cartera.csv` | Retorno diario de la cartera (total, de precio y de dividendos) y del índice de mercado |

## 5. Cómo funciona (en una línea por bloque)

1. **Cartera**: filtra `carteras_E3.csv` por el RUT (sin puntos ni espacios).
2. **Lector del D4** (reglas 1 a 7): días del fondo = fechas de cualquiera de las dos bolsas; versión más alta de cada
   par fecha–ticker; ticker → emisor según la vigencia del maestro; se botan precios posteriores a la salida de bolsa
   y se paga el `retorno_final` el día hábil siguiente; tipo de cambio = último disponible; retorno total en USD
   con *splits* y dividendos, separado en **retorno de precio** (para las σ del D5) y **parte de dividendos** (para q).
3. **D4**: VaR/ES de toda la muestra, *backtest* con ventana móvil (cada día usa solo los días anteriores), Kupiec,
   Christoffersen y beta contra el índice equiponderado.
4. **D5**: curva NSS por grilla con las cotizaciones válidas (versión más alta, estado `ok`, tasas en % pasadas a
   fracción, cada fila convertida a continua según **su** columna de convención, no la nota del proveedor); opciones
   con datos hasta la fecha de valoración; bonos vigentes valorados con la curva.
5. **D6**: T-bill con "." como dato faltante y la última cotización válida; t clásico y Newey–West (Bartlett);
   GARCH(1,1) por grilla de máxima verosimilitud; QLIKE fuera de muestra.

## 6. Cómo la verifiqué

| Verificación | Resultado |
|---|---|
| Mis programas originales `desafio4.R`, `desafio5.R` y `desafio6.R` sobre la base del examen | Las 91 métricas coinciden (dif. relativa máx. 4,6·10⁻¹⁵) |
| `verificacion/verificacion_independiente_E3.py`: rehace las 30 métricas en Python con otros métodos (merge_asof, groupby-shift, lstsq, binomial hacia atrás, relativedelta, statsmodels HAC, lfilter) | 0 de 30 fuera de la tolerancia de 0,01 %, con mi RUT y con 4 RUT más |
| `probar_mi_E3.R` del profesor, con mi RUT y con otro RUT | Todas las pruebas [OK]; 4–6 segundos |
| Los 60 RUT de `carteras_E3.csv` | Los 60 corren sin error |
| Archivos de precios, eventos, maestro, carteras y tipo de cambio con las filas barajadas | Mismas cifras (dif. máx. 5·10⁻¹⁵) |
| RUT escrito con puntos y espacios; rutas con espacios; idioma del sistema en `C` | Mismas cifras |
| RUT que no existe | Se detiene con un mensaje claro |
| Huella (md5) de la carpeta de datos antes y después | Sin cambios |

Para repetir la verificación independiente:

```
python verificacion/verificacion_independiente_E3.py ../base_E3 21364991-4 salida/resultados_E3.csv
```

## 7. Limitaciones

- **Lee el formato de la base del curso**: si una bolsa cambia el separador o el formato de fecha de los precios, el
  lector se detiene (el lector de tasas, bonos y T-bill sí detecta separador, coma decimal y formatos de fecha).
- **Pesos fijos con rebalanceo diario y sin costos de transacción**: el retorno de la cartera es algo optimista.
- **La *put* se valora con Black–Scholes sobre una cuota sintética**: no existe una opción listada sobre esta cartera;
  la volatilidad se supone constante durante el plazo y el precio real de mercado sería distinto (y con *spread*).
- **Parámetros de RiskMetrics y del GARCH del D4/D5 dados, no estimados**; el GARCH del D6 se estima en una grilla
  (paso 0,01), así que su óptimo puede caer en un borde.
- **La escala de las tasas se infiere** (una tasa del Tesoro > 25 % se considera escrita en %): con tasas cercanas a
  cero la regla depende del resguardo por vecinos.
- El índice de mercado es equiponderado con todos los emisores de la base, no un índice publicado.

## 8. Qué partes hice con IA

Usé Claude (Anthropic) como asistente de programación durante todo el curso; el detalle de prompts y verificaciones
está en `prompts_E3.md`.

- **Con IA**: el código base de los desafíos 4, 5 y 6 (escrito con IA y verificado por mí en cada desafío, defendido en
  clase) y su unión en `herramienta_E3.R` (argumentos, lector compartido, salida de 30 métricas); el script de
  verificación en Python; el borrador de este LEEME y del memo.
- **Verificado por mí**: cada regla de los datos contra el enunciado; las cifras contra mis programas originales,
  contra Python y contra `probar_mi_E3.R`; las pruebas con otros RUT y archivos barajados; las decisiones del memo.
- No usé las pautas comentadas publicadas: la herramienta parte de mis propios programas del D4, D5 y D6.

## Estructura

```
herramienta_E3.R                         # la herramienta (un comando)
LEEME.md                                 # este archivo
prompts_E3.md                            # bitácora de uso de IA
verificacion/verificacion_independiente_E3.py
.gitignore                               # impide subir los datos y las salidas
```
