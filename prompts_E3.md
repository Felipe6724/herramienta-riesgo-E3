# Prompts principales y verificación (E3, Parte B)

Felipe Urrutia Acevedo · RUT 21609086-1

Herramienta de IA: Claude (Anthropic), en Claude Code, con acceso a mi carpeta del curso. Escribió el código a partir de mis programas del D4, D5 y D6. Yo revisé y verifiqué cada pieza como se indica abajo.

## 1. Unir las piezas en una herramienta

**Prompt (resumen):**
> "Ahora sí que queda lo último." Luego le entregué el enunciado de la Parte B, la base, `metricas_E3.csv`, `probar_mi_E3.R` y las pautas comentadas del D4 y D5. Le pedí que juntara mis códigos del D4, D5 y D6 en una herramienta que funcione con un solo comando.

**Qué propuso:** un solo script en R (`herramienta_E3.R`) que:
- lee las bases una sola vez;
- toma la cartera del RUT desde `carteras_E3.csv`;
- calcula las tres piezas;
- escribe primero el contrato (`resultados_E3.csv`) y después las salidas complementarias, dentro de un `tryCatch` para que un error en ellas no borre el contrato.

**Qué verifiqué:**
- **El contrato:** `probar_mi_E3.R` dio 15 de 15 OK con mi RUT y con otro RUT (`21072169-K`). Tarda unos 4 segundos.
- **Que usa la cartera del RUT pedido:**
  - con `21.072.169-k` (puntos y k minúscula) da la misma cartera que con `21072169-K`;
  - con un RUT que no existe se detiene con un error claro.
- **Que no usa rutas fijas:** lo corrí desde otra carpeta de salida, y la carpeta de datos no se modifica.

## 2. Las cifras del D4 y del D5 frente a las pautas oficiales

**Prompt (resumen):**
> Le dejé las pautas comentadas del D4 y D5 y le pedí comparar mis cifras con las oficiales.

**Qué verifiqué:** con `verificar/comparar_con_pautas.R`, las 20 métricas del D4 y D5 coinciden con las pautas en 4 RUT distintos. La diferencia relativa es menor que 1e-14; la tolerancia del profesor es 1e-4.

**Error que encontré en lo que propuso la IA:** en mi D5, la IA había propuesto detectar las tasas en porcentaje con la regla `tasa > 1`. La pauta usa `tasa > 0,3`, con el argumento de que ninguna tasa del Tesoro supera el 30%.
- Con esta base da el mismo resultado, porque no hay tasas entre 0,3 y 1.
- Pero una tasa de 0,5% escrita como "0.5" se habría leído como 50% con la regla de la IA.
- Lo corregí a 0,3.

## 3. El D6 (no hay pauta publicada)

**Prompt (resumen):**
> "La del D6 no está": le pedí verificar el D6 de otra forma.

**Qué verifiqué:**
1. Las 25 métricas del D6 son idénticas a las de mi `desafio6.R` entregado, corrido sobre la misma cartera.
2. Con `verificar/verificar_d6.R`:
   - el t de Newey–West de la media y del alfa es igual al de `sandwich::NeweyWest(prewhite = FALSE, adjust = FALSE)`;
   - el alfa, la beta y el t clásico son iguales a los de `lm()`.
3. **Error conocido de la IA (D6):** su primera verificación usó `NeweyWest` con las opciones por defecto, que preblanquean (`prewhite = TRUE`) y cambian el t. La regla del curso es Bartlett sin preblanqueo, por eso fijé `prewhite = FALSE`.
4. **GARCH:** el óptimo de la grilla cae en el borde (α = 0,01, β = 0,50). Lo comprobé con `optim` sin grilla, que da α ≈ 0: la volatilidad casi no se agrupa. Lo declaro como limitación.

## 4. El memo

**Prompt (resumen):**
> Que todas las cifras del memo salgan de la herramienta (trazabilidad), en una página.

**Qué propuso:** una plantilla HTML con marcadores `{{METRICA|formato}}` y un script (`memo/armar_memo_E3.py`) que los reemplaza con los CSV de la salida y deja la lista en `trazabilidad_memo_E3.csv`.

**Errores que encontré al revisar el memo renderizado:**
- En el primer borrador había marcadores que no existían en la salida (por ejemplo, el strike de la put escrito a mano) y una frase rota.
- La pérdida de los bonos aparecía como "pierden −5,87%", con doble negativo.
- Lo corregí:
  - agregué esas cifras a la herramienta (`K_PUT`, `T_MESES`, `COLA_VAR`, `ESPERADOS_GARCH_OOS`);
  - agregué un formato de valor absoluto en la plantilla.

**Decisiones del memo (mías, con las cifras de la herramienta):**
- **VaR histórico.** Pasa Kupiec y tiene la mejor independencia. La normal subestima el ES.
- **Comprar la put.** El collar renuncia a la ganancia sobre +7,4%.
- **Suerte del mercado.** El alfa no es significativo.
- **Varianza histórica.** Tiene el menor QLIKE fuera de muestra.

## 5. Repositorio y LEEME

**Prompt (resumen):**
> Armar el repositorio con el LEEME que pide el enunciado, sin subir datos del curso.

**Qué verifiqué:**
- El `.gitignore` excluye todos los CSV, la base y las pautas.
- El comando del LEEME funciona tal como está escrito en una carpeta limpia: cloné el repositorio y lo ejecuté.
