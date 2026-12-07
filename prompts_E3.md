# prompts_E3.md — Prompts principales y qué verifiqué de cada respuesta

**Estudiante:** Santiago Somalo · **RUT:** 21608538-8 (216085388)
**Herramienta de IA:** Claude (Anthropic), en un proyecto con acceso a mi carpeta "Progra en finanzas" (enunciados y programas de los desafíos 4, 5 y 6, y la carpeta Examen).

---

## Prompt 1 — Resolver el examen a partir de mis desafíos

> "necesito que hagas todo lo relacionado con lo que esta en la carpeta examen dentro de la carpeta progra en finanzas, de tal forma que leas el enunciado, corrijas todos los errores posibles en las respectivas bases de datos y me des un codigo de R pertinente que permita resolver lo pedido. De ser necesario utiliza los desafios de los chats anteriores dentro de este proyecto, creo que se deben usar en los desafios 4,5 y 6."

**Qué propuso la IA**
- Leyó el enunciado E3 – Parte B, `metricas_E3.csv`, `probar_mi_E3.R` y los enunciados del D4, D5 y D6.
- Revisó cada archivo de `base_E3.zip` y listó los problemas de los datos.
- Armó `herramienta_E3.R`, un solo comando que reutiliza la lógica de mis `desafio4.R`, `desafio5.R` y `desafio6.R`. Toma la cartera del RUT desde `carteras_E3.csv` y escribe las 30 métricas en el orden pedido.
- Además genera una bitácora de datos (`calidad_datos_E3.csv`) y las bases corregidas (`salida/datos_limpios/`), sin modificar la carpeta de datos.
- Escribió el `LEEME.md` y un borrador del memo.

**Qué verifiqué**
1. **Problemas de los datos.** Abrí los archivos y comparé las cantidades con la bitácora:
   - 20.298 filas de precios repetidas con otra versión (12.368 en Santiago y 7.930 en Nueva York).
   - 1.799 filas posteriores a la salida de bolsa.
   - 24 emisores con cambio de ticker.
   - 162 días sin tipo de cambio.
   - Tasas: 9 en %, 3 versiones antiguas y 3 cotizaciones stale.
   - El bono BF01 venció antes de la fecha de valoración (2023-09-29).
   - En la T-bill: 148 días marcados con "." y fechas en formato mes/día/año.
2. **Mismas cifras que mis desafíos.** Corrí mis `desafio4.R`, `desafio5.R` y `desafio6.R` originales sobre la base del examen con mi cartera. Las 91 métricas (31 + 35 + 25) coinciden con la herramienta.
3. **Verificación independiente.** Se rehízo el lector del D4 en Python (pandas) desde cero. N_DIAS, RET_ACUM, VaR, ES, VaR normal, incumplimientos, beta, q, σ histórica, t clásico, t de Newey–West y alfa dan lo mismo. El Newey–West también coincide con `statsmodels` (HAC sin corrección por muestra pequeña).
4. **Propiedades.** Paridad put–call = 0. Binomial y Monte Carlo cerca de Black–Scholes. La put recalculada a mano da 2,3482 y la delta −0,3130. ES ≥ VaR. GARCH estacionario.
5. **Parámetros por pieza.** Cada pieza usa su propio archivo de parámetros:
   - D4: inicio 2015-06-01, α = 0,975, ventana 300.
   - D5: fecha de valoración 2023-09-29.
   - D6: inicio 2016-01-04, α = 0,95, λ = 0,90.

---

## Prompt 2 — El RUT

> "mi rut es 216085388, hazlo en base a ese y si es necesario cambiar todo para que no este alterado"

**Qué respondió la IA:** que en `carteras_E3.csv` mi RUT figura como `21608538-8` y que la herramienta compara el RUT sin puntos ni guion.

**Qué verifiqué:** corrí la herramienta con `216085388` y con `21608538-8`. La cartera (20 emisores, los pesos suman 1) y las 30 métricas salen idénticas.

---

## Prompt 3 — Comparar con la prueba del profesor

> "dame un codigo de R para correrlo y poder compararlo con el probar mi entrega"

**Qué propuso la IA:** `correr_y_probar_E3.R`, un archivo de ayuda que no se entrega. Corre la herramienta, ejecuta `probar_mi_E3.R` sin modificarlo y compara las 30 métricas con la tolerancia del examen (0,01 %).

**Qué verifiqué:** 15 `[OK]` y 0 `[FALLA]`, y 30 de 30 métricas iguales.

---

## Prompt 4 — Error al ejecutar en RStudio

> "me tira esos errores al correr el herramentas" (con una captura: `Error: Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>`)

**Qué propuso la IA:** explicó que el error aparece porque ejecuté el archivo con *Source*, que no le pasa los 3 argumentos. Agregó que, si se ejecuta sin argumentos en RStudio, use `base_E3`, mi RUT y la carpeta `salida`. Desde la terminal sigue usando los 3 argumentos, como lo correrá el profesor.

**Qué verifiqué:** con *Source* y desde la terminal salen las mismas 30 métricas.

---

## Errores que encontré en lo que propuso la IA

1. **La primera versión no corría desde RStudio.** Ejecutada con *Source* se detenía con un mensaje de uso, porque solo aceptaba argumentos de la terminal. Lo detecté al correrla en mi computador (Prompt 4) y se corrigió.
2. **El primer comparador no encontraba la salida de la prueba del profesor.** La IA corría `probar_mi_E3.R` en un proceso aparte. Ese proceso guarda su salida en una carpeta temporal que se borra al terminar, así que la comparación decía "No encontré la salida". Se corrigió ejecutando el archivo del profesor dentro de la misma sesión, sin modificarlo.
3. **Trampa nueva de los datos que había que revisar.** En la base del examen, `salidas_de_bolsa.csv` viene con `;`, coma decimal y una columna extra (`evento`), y `retorno_final` quedó en la 4.ª columna. Si se leyera por posición, el retorno final saldría mal. Verifiqué que se lea por nombre de columna. Son 39 salidas, 3 de ellas de mi cartera (EMI4758, EMI3166 y EMI1504), y sus retornos finales entran el primer día hábil después de su último día.
4. **El memo es un borrador.** Las decisiones (VaR histórico, no cubrir, sin evidencia de habilidad) las revisé contra mis cifras. La redacción final y la defensa son mías.

## Qué hice yo

- Elegí reutilizar mis programas del D4, D5 y D6 en vez de la pauta.
- Revisé que cada regla de los enunciados se aplicara.
- Corrí la herramienta y la prueba del profesor en mi computador.
- Revisé el memo.
- Subí el repositorio y grabé el video explicando la herramienta.
