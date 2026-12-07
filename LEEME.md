# Herramienta de riesgo E3 — Programación en Finanzas (FIN443, UAI 2026)

Autor: Santiago Somalo

## Qué preguntas responde

Con un solo comando, sobre datos crudos que no ha visto antes, responde las preguntas del comité de inversiones para la cartera de un RUT:

1. **¿Cuánto puede perder la cartera en un día y qué modelo de VaR conviene?** (pieza D4): VaR y ES histórico y normal, backtest de cinco modelos (histórico, normal, RiskMetrics, GARCH y FHS), Kupiec, Christoffersen, Z2 de Acerbi–Székely y beta contra el índice de mercado.
2. **¿Conviene cubrir la cartera y cuánto riesgo de tasas tienen los bonos?** (pieza D5): curva Nelson–Siegel–Svensson, put europea (Black–Scholes–Merton, binomial y Monte Carlo), griegas, collar de costo cero, valor, duración, convexidad y DV01 de los bonos, y shock de +100 pb.
3. **¿El retorno es habilidad o suerte y qué modelo de volatilidad pronostica mejor?** (pieza D6): t clásico y de Newey–West del exceso de retorno, alfa y beta con errores de Newey–West, GARCH(1,1) estimado por grilla y validación fuera de muestra con QLIKE.

## Instalación

- R 4.x (probado con R 4.3). **Solo usa R base**: no hay que instalar paquetes.
- Opcional: si `data.table` está instalado lo usa para leer más rápido (`install.packages("data.table")`). Las cifras son idénticas con o sin él.

## Comando exacto

Desde una terminal, en la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo:

```
Rscript herramienta_E3.R ../base_E3 21608538-8 salida
```

- `<carpeta_datos>`: la carpeta descomprimida de `base_E3.zip` (`maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`).
- `<RUT>`: cualquier RUT de `carteras_E3.csv`. Se acepta con o sin puntos (`21.608.538-8` o `21608538-8`).
- `<carpeta_salida>`: se crea si no existe.

En Windows, si `Rscript` no está en el PATH, use la ruta completa, por ejemplo `"C:\Program Files\R\R-4.5.1\bin\Rscript.exe" herramienta_E3.R ...`, o la pestaña *Terminal* de RStudio.

Tarda unos 20 a 60 segundos. **No modifica la carpeta de datos** y no usa rutas fijas.

## Qué archivos produce (en `<carpeta_salida>`)

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | `metrica,valor`: las 30 métricas de `metricas_E3.csv`, en ese orden, en fracciones y con punto decimal |
| `riesgo_D4.csv` | Las 31 métricas del D4 |
| `backtest_D4.csv` | Backtest día a día de los cinco modelos de VaR |
| `resultados_D5.csv` | Las 35 métricas del D5 |
| `resultados_D6.csv` | Las 25 métricas del D6 |
| `calidad_datos_E3.csv` | Bitácora de datos: cada problema encontrado, en qué archivo, cuántas filas o días afecta y cómo se trató |
| `serie_cartera.csv` | Retorno diario de la cartera (total, de precio y parte dividendo) y del índice de mercado |
| `cartera.csv` | La cartera del RUT (id, peso) |
| `datos_limpios/` | Bases corregidas: precios sin duplicados, con id vigente, en USD y con split y dividendo del día; tipo de cambio rellenado; tasas en fracción y continuas; bonos vigentes; T-bill ordenada y sin faltantes; salidas de bolsa en formato estándar |

## Problemas de los datos que corrige

Las reglas son las de los enunciados del D4, D5 y D6:

| Archivo | Problema | Tratamiento |
|---|---|---|
| precios_SCL / precios_NYC | Filas desordenadas; formato chileno (`;`, coma decimal, dd/mm/aaaa) en Santiago | Se detecta el formato y se ordena |
| precios_SCL / precios_NYC | Filas corregidas (par fecha–ticker repetido) | Vale la `version` más alta |
| maestro_emisores | Emisores que cambiaron de ticker | Cada fila se asigna al id cuyo ticker estaba vigente en esa fecha |
| salidas_de_bolsa | Precios después de `ultimo_dia`; el archivo viene con `;`, coma decimal y una columna extra | Esas filas no cuentan; se paga `retorno_final` el primer día hábil siguiente; las columnas se leen por nombre |
| tipo_cambio | Faltan días | Se usa el último valor disponible anterior |
| eventos_corporativos | Splits y dividendos fuera de los precios | Se ajusta el retorno total con k y D del día |
| tasas_mercado | Nota falsa del proveedor, tasas en % y en fracción, plazos en días y meses, tres convenciones, versiones repetidas, cotizaciones stale | Se salta la nota; todo se pasa a fracción, años y tasa cero continua; vale la última versión; solo estado ok |
| bonos_fondo | Bono vencido antes de la fecha de valoración | Solo se valoran los vigentes |
| bases del D4 (en la pieza D5) | Datos posteriores a la fecha de valoración | En la pieza D5 se usa solo información hasta `fecha_valoracion` |
| tbill_3m | Fechas mes/día/año desordenadas, `.` como faltante, tasa en % anual, días sin cotización | Se leen bien; rf = DTB3/100/252 con la última cotización válida en o antes de cada día |

## Cómo la verifiqué

1. **Contra mis desafíos.** Corrí mis programas del D4, D5 y D6 sobre la base del examen con la misma cartera: las 91 métricas coinciden con la herramienta (diferencia relativa máxima de 4·10⁻¹⁵).
2. **Implementación independiente.** Rehíce el lector del D4 en Python (pandas) desde cero: N_DIAS, RET_ACUM, VaR, ES, VaR normal, incumplimientos, beta, q, σ histórica, t clásico, t de Newey–West y alfa coinciden. Newey–West también coincide con `statsmodels` (HAC, sin corrección por muestra pequeña).
3. **Propiedades.** Paridad put–call = 0; binomial y Monte Carlo a menos de 1,1 errores estándar de Black–Scholes; delta de la put coincide con la derivada numérica; ES ≥ VaR; GARCH estacionario.
4. **Contrato.** `probar_mi_E3.R` pasa todas las pruebas con mi RUT y con otros RUT (ver abajo). También funciona con el RUT escrito con puntos y con rutas que tienen espacios.

```
Rscript probar_mi_E3.R "Rscript herramienta_E3.R" ../base_E3 21608538-8
```

## Limitaciones

- Las cifras son tan buenas como las reglas del curso: pesos fijos con rebalanceo diario, retorno 0 los días sin fila del emisor, y un dividendo con fecha ex en un día sin precio del emisor no se registra.
- La opción supone Black–Scholes (volatilidad constante y retornos lognormales) sobre una cuota que no transa; el precio real de una put sobre la cartera puede ser otro.
- GARCH se estima en una grilla discreta; si el óptimo cae en un borde (por ejemplo, α = 0,01) el verdadero óptimo está fuera de la grilla.
- La validación fuera de muestra usa una sola cartera y un solo período.
- La detección de tasas en % usa una regla (|tasa| > 20 % o comparación con plazos vecinos): una tasa realmente cercana a cero podría clasificarse mal.

## Qué partes hice con IA

Usé Claude (Anthropic) para: unir mis programas del D4, D5 y D6 en un solo script con argumentos de línea de comandos; seleccionar la cartera desde `carteras_E3.csv`; generar la bitácora de calidad y las bases limpias; y redactar este LEEME. La lógica de cada pieza viene de mis entregas de los desafíos. Las verificaciones de arriba las revisé yo. El detalle está en `prompts_E3.md`.

**No se suben los datos del curso** (ni la base del examen ni la de los desafíos): ver `.gitignore`.
