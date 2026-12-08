# Bitácora de Prompts y Verificación — Examen Final (E3, Parte B)

**Curso:** Programación en Finanzas (FIN443) — Magíster en Finanzas, UAI 2026  
**Estudiante:** Claus Tapia Gómez (RUT: 21371848-7)  

## Prompt 1: Análisis de requisitos y estructura CLI
> *"Debo hacer la siguiente parte de mi examen (E3 - Parte B), necesito que analices el enunciado y me generes una arquitectura en R que funcione con un solo comando `Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>`, sin rutas fijas, procesando las piezas de D4, D5 y D6 y entregando `resultados_E3.csv` con las 30 métricas en orden exacto."*

* **Qué se verificó de la respuesta:** Se contrastó la lista de 30 métricas contra `metricas_E3.csv` y las reglas de los enunciados D4, D5 y D6. Se confirmó que `MEJOR_MODELO` debía codificarse numéricamente (`1` = Histórica, `2` = RiskMetrics, `3` = GARCH) según la Regla E del Desafío 6 para cumplir con la validación numérica estricta de `Probar_mi_E3.R`.

## Prompt 2: Integración completa del código en `data.table` y manejo de trampas de datos
> *"Construye el script completo `herramienta_E3.R` en R usando `data.table` para procesar los 13 archivos de `base_E3.zip`, aplicando todas las reglas de limpieza de precios SCL/NYC, cambios de ticker, tipo de cambio con huecos, eventos corporativos, salidas de bolsa, ajuste de curva Nelson-Siegel-Svensson, opciones Merton, valoración de bonos, Newey-West y estimación GARCH/QLIKE."*

* **Errores detectados y correcciones realizadas tras verificar:**
  1. **Trampa en `tasas_mercado.csv`:** La primera línea del archivo contiene un comentario (`# Nota del proveedor: todas las tasas... están expresadas en capitalización continua`) que contradice la columna `convencion` y mezcla tasas expresadas en porcentaje (`4.5143`) con tasas en fracción (`0.045523`), además de filas `stale` y versiones antiguas. Se verificó que `fread(..., comment.char = "#")` omitiera el encabezado comentado y se implementó la normalización condicional (`tasa > 0.5 -> tasa / 100`) seguida de la conversión exacta según `convencion`.
  2. **Rutas relativas en Windows/RStudio y formato de argumentos:** Al ejecutar inicialmente el validador desde otro directorio de trabajo, se verificó que `herramienta_E3.R` validara la existencia de `<carpeta_datos>` y normalizara el `<RUT>` (`toupper(trimws(...))`) para evitar fallos por espacios o mayúsculas en el dígito verificador `K`.
  3. **Validación integral:** Se ejecutó `Probar_mi_E3.R` con el RUT `21371848-7`, comprobando el cumplimiento de las 15 aserciones de integridad matemática y de formato en 9 segundos de ejecución.

## Prompt 3: Redacción ejecutiva del Memorándum y documentación del repositorio
> *"Con los resultados reales obtenidos en `resultados_E3.csv` para mi RUT `21371848-7`, redacta el memorándum ejecutivo de una página para el Comité de Inversiones (`memo_E3.pdf`) y la documentación técnica (`LEEME.md`) cumpliendo todas las preguntas de la rúbrica."*

* **Qué se verificó de la respuesta:** Se auditó que cada cifra citada en `memo_E3.pdf` coincidiera exactamente con los valores generados en `resultados_E3.csv` ($N = 2.616$, $\text{RET\_ACUM} = 253,73\%$, $\text{VAR\_HIST} = 1,666\%$, $\text{ES\_HIST} = 2,196\%$, $p_{\text{Kupiec}} = 0,682$, $p_{\text{CC}} = 0,551$, $\text{BS\_PUT} = 2,010\%$, $K_c = 107,87$, $\text{VALOR\_BONOS} = 65,71\text{ MM}$, $\text{DURACION\_MOD} = 6,19$, $\text{CAMBIO\_SHOCK\_REAL} = -5,87\%$, $\text{ALFA\_ANUAL} = -3,82\%$, $\text{QLIKE\_HIST} = -8,639$) y se limpiaron los caracteres de formato para asegurar que el documento ocupara exactamente una página legible.