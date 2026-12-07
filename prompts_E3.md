# Prompts principales y qué verifiqué (E3, Parte B)

Herramienta de IA: **Claude (Anthropic)**, en el proyecto "Programación en Finanzas", conectado a mi carpeta del curso.
Regla que seguí: la IA escribe el código; yo verifico cada cifra con evidencia antes de aceptarla.

## E3 (lunes 7-12-2026)

| # | Prompt (resumen fiel) | Qué hizo la IA | Qué verifiqué yo | Decisión |
|---|---|---|---|---|
| 1 | "Necesito que me ayudes a realizar el siguiente trabajo para mi E3. Lee las instrucciones…" (adjunté el enunciado, `metricas_E3.csv`, `probar_mi_E3.R` y `base_E3.zip`) | Leyó el enunciado y los enunciados del D4, D5 y D6 de mi carpeta, y mis programas `desafio4.R`, `desafio5.R` y `desafio6.R` | Que cada una de las 30 métricas tenga su definición en el enunciado del desafío correspondiente | Aceptado |
| 2 | (misma sesión) Inspeccionar la base nueva antes de programar | Script de inspección: pesos por RUT, duplicados, tickers fuera del maestro, rangos de fechas, tasas, bonos, T-bill | Que aparecen las trampas conocidas en otro orden: 20.298 filas corregidas, 24 cambios de ticker, 162 días sin tipo de cambio, 1.799 filas posteriores a salidas, tasas en % y con convenciones distintas a la nota del proveedor, 3 versiones antiguas, 3 *stale*, 1 bono vencido, 148 "." en la T-bill | Aceptado |
| 3 | Unir los tres desafíos en un comando `Rscript herramienta_E3.R <datos> <RUT> <salida>` | `herramienta_E3.R`: lector del D4 una sola vez, retorno separado en precio y dividendo, D4, D5 y D6 | (a) Correr mis 3 programas originales sobre la misma base: 91 métricas iguales (dif. 4,6·10⁻¹⁵). (b) Que el retorno total = precio + dividendo da lo mismo que la fórmula del D4 | Aceptado |
| 4 | Verificación independiente en otro lenguaje | `verificacion_independiente_E3.py` (pandas/statsmodels, otros métodos) | 0 de 30 métricas fuera de la tolerancia de 0,01 %, con mi RUT y 4 RUT más | Aceptado |
| 5 | Probar el contrato | `probar_mi_E3.R` con mi RUT y con otro; los 60 RUT; filas barajadas; RUT con puntos; rutas con espacios; idioma `C`; RUT inexistente | Todo OK; la carpeta de datos no cambia (md5) | Aceptado |
| 6 | Borrador del LEEME y del memo | Textos con las cifras de `resultados_E3.csv` y `detalle_*.csv` | Que cada cifra del memo sale de un archivo de salida; la decisión de cobertura y de modelo la tomé yo | Ajustado por mí |

## Errores de la IA que encontré en el curso (y siguen corregidos en la herramienta)

1. **Quitar tildes con `gsub`/`chartr` (D5)**: la primera versión se caía en un computador con idioma "C" (la palabra
   "años" no se reconocía). Se cambió por `iconv(..., to = "ASCII")`. En el E3 lo volví a probar con `LC_ALL=C`: mismas cifras.
2. **Escala de las tasas con 2 vecinos (D5)**: la IA propuso decidir si una tasa estaba en % mirando 2 vecinos;
   un vecino mal leído contaminaba al otro. Se pasó a 4 vecinos y a repetir hasta que no cambie nada.
3. **Definición de q (D5)**: la IA usó la de una clase y no la del enunciado (suma de la parte de dividendos de los
   últimos 252 días). Se reemplazó por la del enunciado.
4. **Newey–West con paquetes (trampa de IA advertida en la clase 5b, D6)**: `sandwich::NeweyWest` y `statsmodels` traen por defecto
   corrección por grados de libertad (y *prewhitening* en `sandwich`). El enunciado pide sin corrección:
   la herramienta lo calcula a mano y la verificación usa `use_correction=False`.
5. **Referencias (D6)**: un DOI que la IA "recordaba" correspondía a otro documento en Crossref. Desde entonces todo
   DOI se verifica (en el E3 no se usan referencias).

## Qué no hizo la IA
- No tuvo acceso a mi computador fuera de la carpeta del curso, ni subió datos del curso a GitHub (`.gitignore` excluye `*.csv`).
- La decisión de modelo de VaR y de cobertura del memo es mía.
