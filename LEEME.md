# Herramienta de riesgo de cartera

Felipe Urrutia Acevedo · FIN443 Programación en Finanzas (UAI, Magíster en Finanzas 2026) · Examen E3, Parte B

Toma datos crudos de dos bolsas (Santiago en CLP y Nueva York en USD) y la cartera de un RUT, y con **un solo comando** entrega el riesgo de la cartera, el costo de cubrirla, el riesgo de tasas de los bonos del fondo y si su retorno es habilidad o suerte.

## Qué preguntas responde

| Pieza | Pregunta | Métricas |
|---|---|---|
| D4 | ¿Cuánto puede perder la cartera en un día y qué modelo de VaR pasa el backtest? | VaR y ES histórico y normal, backtest con Kupiec y Christoffersen, beta contra el mercado |
| D5 | ¿Conviene cubrir con una put o un collar? ¿Cuánto pierden los bonos si las tasas suben? | Curva Nelson–Siegel–Svensson, put Black–Scholes, delta, strike del collar de costo cero, valor, duración y convexidad de los bonos y shock de +100 pb |
| D6 | ¿El retorno es habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor? | t clásico y de Newey–West, alfa y beta contra el mercado, GARCH(1,1) por grilla y QLIKE fuera de muestra (histórica, RiskMetrics, GARCH) |

El recorrido es: **datos crudos → retornos en USD → riesgo → cobertura y tasas → habilidad**.

## Instalación

- R 4.3 o superior (probado con R 4.6.0).
- Un paquete: `data.table`.

```r
install.packages("data.table")
```

Los scripts de verificación usan además `sandwich`, que es opcional para la herramienta. Para armar el memo se necesitan Python 3 y Google Chrome, también opcionales.

## Cómo ejecutarla

Desde la carpeta del repositorio:

```bash
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo:

```bash
Rscript herramienta_E3.R ../base_E3 21609086-1 salida
```

- El RUT puede venir con o sin puntos, y con `k` o `K` (`21.072.169-k` funciona igual que `21072169-K`).
- Si el RUT no está en `carteras_E3.csv`, la herramienta se detiene con un mensaje claro.
- Tarda unos 5 segundos.

## Dónde poner los datos

En `<carpeta_datos>` van los archivos de la base, con sus nombres originales. Esos datos **no** están en el repositorio.

- **Del D4:** `maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv` y `parametros_riesgo.csv`.
- **Del D5:** `tasas_mercado.csv`, `bonos_fondo.csv` y `parametros_D5.csv`.
- **Del D6:** `tbill_3m.csv` y `parametros_D6.csv`.
- **La cartera:** `carteras_E3.csv`, con las columnas `rut,id,peso`.

La herramienta solo lee esa carpeta y nunca la modifica. Tampoco usa rutas fijas.

## Qué archivos produce

En `<carpeta_salida>`, que se crea si no existe, escribe:

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | **El contrato:** las 30 métricas (`metrica,valor`) en fracciones, con punto decimal |
| `riesgo_D4.csv` | Las 31 métricas del D4, incluidos los VaR para mañana y el backtest de RiskMetrics, GARCH y FHS |
| `backtest_modelos_D4.csv` | Incumplimientos, Kupiec, independencia y cobertura condicional de los 5 modelos de VaR |
| `resultados_D5.csv` | Las 34 métricas del D5: curva, binomial, Monte Carlo, griegas, DV01, etc. |
| `resultados_D6.csv` | Las 25 métricas del D6 |
| `calidad_datos_E3.csv` | Problemas de los datos crudos que se corrigieron, con su conteo |
| `cifras_memo_E3.csv` | Cifras adicionales que usa el memo |

## Reglas de los datos que aplica

Son las reglas de los enunciados del D4, D5 y D6.

**D4: precios, retornos y mercado**
1. **Formato de cada archivo.** Se detecta al leerlo: `;` con coma decimal, o `,` con punto decimal. Las fechas pueden venir como `aaaa-mm-dd`, `dd/mm/aaaa` o `dd-mm-aaaa`, y se saltan las líneas de comentario `#`.
2. **Días hábiles del fondo.** Son la unión de las fechas de ambas bolsas.
3. **Filas corregidas.** Si un par fecha–ticker aparece repetido, vale la versión más alta.
4. **Ticker → id.** Cada ticker se asigna al emisor según la vigencia de `maestro_emisores.csv`, porque hay cambios de ticker.
5. **Salidas de bolsa.** Los precios posteriores a `ultimo_dia` no cuentan. El `retorno_final` se aplica el primer día hábil del fondo después de esa fecha.
6. **Tipo de cambio.** Se usa el último valor disponible en la fecha o antes.
7. **Retorno total en USD:** `((P·k + D)/X) / (P_ant/X_ant) − 1`, con splits (k) y dividendos (D).
8. **Mercado.** Es el promedio simple de todos los emisores con retorno ese día. Si un emisor de la cartera no tiene fila ese día, su retorno es 0.

**D5: tasas y bonos**
1. Se usa la versión más alta de cada instrumento y solo las cotizaciones con estado `ok`.
2. Una tasa mayor que 0,3 viene en %, así que se divide por 100.
3. Los plazos en días y meses se pasan a años.
4. Todas las tasas se pasan a capitalización continua, según su columna de convención. La nota del proveedor que dice "todas continuas" es falsa.
5. Los bonos vencidos a la fecha de valoración no se valoran.

**D6: tasa libre de riesgo**
1. La fecha de la T-bill viene en formato de EE.UU. El orden se decide mirando los datos.
2. Un `"."` significa que no hay dato: se usa la cotización válida anterior.
3. La tasa viene en % anual y se convierte con `DTB3/100/252`.

## Cómo la verifiqué

1. **El contrato.** `probar_mi_E3.R` (del curso) da 15 de 15 OK, con mi RUT y con otro RUT (`21072169-K`).
2. **Las cifras del D4 y D5 contra las pautas oficiales.** `verificar/comparar_con_pautas.R` compara las 20 métricas de esas piezas con las pautas comentadas del D4 y D5. Las pautas no se suben porque son material del curso.
   - Con 4 RUT distintos (`21609086-1`, `20298170-4`, `21556919-5`, `22870187-4`) coinciden las 20 de 20, con una diferencia relativa menor que 1e-14.
   - La tolerancia del profesor es 1e-4.
3. **El D6 contra métodos independientes.** `verificar/verificar_d6.R` da los mismos valores (diferencia menor que 1e-8):
   - El t de Newey–West de la media y del alfa es igual al de `sandwich::NeweyWest(prewhite = FALSE, adjust = FALSE)`.
   - El alfa, la beta y el t clásico son iguales a los de `lm()`.
4. **El D6 contra mi entrega del D6.** Las 25 métricas son idénticas a las de mi `desafio6.R` corrido sobre la misma cartera. No hay pauta publicada del D6.
5. **Casos borde:**
   - Un RUT con puntos y `k` minúscula da la misma cartera.
   - Un RUT inexistente se detiene con un error claro.
   - La ejecución tarda unos 4 segundos, cuando el límite es 30 minutos.

## Limitaciones

- **Parámetros dados, no estimados.** λ de RiskMetrics y los GARCH del D4 y D5 vienen de los archivos de parámetros. Solo el GARCH del D6 se estima.
- **El GARCH del D6 se estima con una grilla:** α entre 0,01 y 0,30, y β entre 0,50 y 0,98. Con esta base, el óptimo cae en el borde (α = 0,01, β = 0,50). Sin grilla (`optim`), el óptimo es α ≈ 0: la volatilidad de la cartera casi no se agrupa.
- **Una sola historia.** El backtest y la comparación fuera de muestra usan un solo período; no hay ventanas móviles.
- **Supuestos de Black–Scholes.** La put supone retornos lognormales, aunque la cartera tiene colas más gruesas (ES histórico > ES normal). Además, no hay mercado para una put sobre esta cartera, así que habría que comprarla OTC.
- **Formato de fechas.** Si un archivo futuro de la T-bill viniera día/mes sin ningún día mayor que 12, el orden no se puede deducir de los datos.

## Qué partes hice con IA

Usé Claude (Anthropic) como asistente de programación. El detalle de los prompts y de lo que verifiqué en cada respuesta está en `prompts_E3.md` (va en la entrega).

- **Escrito con IA:**
  - El código de `herramienta_E3.R`, que une mis programas del D4, D5 y D6.
  - Los scripts de `verificar/`.
  - La plantilla y el armado del memo (`memo/`).
- **Lo que hice yo:**
  - Decidí la estructura (un solo script en R y la salida del contrato primero).
  - Revisé cada regla contra los enunciados.
  - Comparé con las pautas y con mi D6.
  - Ejecuté las pruebas.
  - Tomé las decisiones del memo.
- **Base de cada pieza:**
  - D4, D5 y D6 parten de mis propias entregas.
  - En el D5 cambié el umbral para detectar tasas en %: pasó de 1 a 0,3, como en la pauta comentada del D5. Con esta base da lo mismo, pero una tasa de 0,5% se habría leído mal con el umbral 1.

## Estructura

```
herramienta_E3.R            la herramienta (el único archivo necesario)
verificar/
  comparar_con_pautas.R     D4 y D5 contra las pautas oficiales
  verificar_d6.R            D6 contra sandwich, lm y optim
memo/
  memo_E3_plantilla.html    memo con marcadores {{METRICA|formato}}
  armar_memo_E3.py          llena la plantilla con las salidas (trazabilidad)
  memo_E3.pdf               memo al comité, con mi cartera
LEEME.md
```

Para regenerar el memo:

```bash
python3 memo/armar_memo_E3.py salida
```

Luego se imprime `memo/memo_E3.html` a PDF.
