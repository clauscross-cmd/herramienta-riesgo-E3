# Herramienta Integrada de Gestión de Riesgos (E3 - Parte B)

**Curso:** Programación en Finanzas (FIN443) — Magíster en Finanzas, UAI 2026  
**Autor:** Claus Tapia Gómez (RUT: 21371848-7)  

## 1. ¿Qué preguntas responde la herramienta?
Este sistema automatiza de extremo a extremo la limpieza de bases crudas multi-bolsa (Santiago y Nueva York) y entrega la evidencia cuantitativa para responder cuatro preguntas del Comité de Inversiones sobre cualquier cartera asignada por RUT:
1. **Riesgo de mercado y backtesting (D4):** ¿Cuál es el VaR y Expected Shortfall diario (Histórico y Normal) de la cartera, qué modelo supera las pruebas estadísticas de frecuencia (Kupiec) e independencia (Christoffersen), y cuál es su beta contra el índice de mercado?
2. **Cobertura con derivados (D5):** ¿Cuál es el costo de proteger la cuota accionaria mediante una opción Put europea (Black-Scholes-Merton con dividendos continuos) y qué precio de ejercicio $K_c$ permite estructurar un Collar de costo cero?
3. **Riesgo de renta fija (D5):** ¿Cuál es el valor presente, la duración modificada efectiva, la convexidad y la caída real ante un shock paralelo de tasas sobre la cartera de bonos vigentes descontada con una curva Nelson-Siegel-Svensson?
4. **Habilidad vs. suerte y pronóstico de volatilidad (D6):** ¿El exceso de retorno sobre la tasa libre de riesgo y el alfa CAPM (con errores estándar robustos Newey-West) evidencian habilidad o azar, y qué modelo (Histórico, RiskMetrics o GARCH(1,1)) minimiza la pérdida QLIKE fuera de muestra?

## 2. Requisitos e instalación
El programa está desarrollado en **R** (probado en R 4.6.0) y utiliza el paquete `data.table` para procesamiento vectorizado rápido. Para instalarlo antes de la primera ejecución, corra en la consola de R:

    install.packages("data.table")

## 3. Datos y comando exacto de ejecución
Los 13 archivos de datos de la base (`maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`) deben ubicarse en una carpeta externa al repositorio (no se suben a GitHub). La herramienta no modifica la carpeta de datos ni utiliza rutas fijas.

Desde la carpeta raíz del repositorio, ejecute en terminal:

    Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>

**Ejemplo de ejecución con mi RUT:**

    Rscript herramienta_E3.R ../base_E3 21371848-7 ./salida_final

**Archivo generado:** Crea `<carpeta_salida>/resultados_E3.csv` con las columnas `metrica,valor`, las 30 métricas exigidas en el orden de `metricas_E3.csv`, punto decimal y unidades expresadas en fracción (no en porcentaje).

## 4. Cómo se verificó
* **Auditoría automatizada:** Se ejecutó el script de validación `Probar_mi_E3.R` sobre la base del examen (`base_E3`) con mi RUT (`21371848-7`) y con carteras alternativas de `carteras_E3.csv`, aprobando las 15 verificaciones de contrato, formato y coherencia financiera ($ES \ge VaR$, $\Delta_{\text{put}} \in (-1, 0)$, $K_{\text{call}} > S_0$, estacionariedad $\hat{\alpha} + \hat{\beta} < 1$, selección mínima de QLIKE) en ~9 segundos de ejecución.
* **Control de anomalías en datos crudos:** Se verificó explícitamente la deduplicación por `version` máxima en precios y tasas, el mapeo de cambios de ticker según ventanas `[desde, hasta]`, el arrastre del último tipo de cambio disponible, el truncamiento de precios posteriores a `ultimo_dia` en salidas de bolsa con retorno terminal al día hábil siguiente, la homogeneización de escalas (`%` vs. fracción) y convenciones de tasa en `tasas_mercado.csv`, y la imputación hacia adelante de feriados (`"."`) en `tbill_3m.csv`.

## 5. Limitaciones
* **Fricciones de mercado:** El cálculo de retornos de cartera asume pesos fijos con rebalanceo diario continuo sin costos de transacción, impuestos ni restricciones de liquidez o puntas bid-ask.
* **Supuestos paramétricos:** El modelo GARCH(1,1) se estima bajo distribución normal condicional con media cero sobre una grilla discreta y parámetros estáticos fuera de muestra, mientras que la sensibilidad de renta fija evalúa únicamente desplazamientos paralelos de la curva Nelson-Siegel-Svensson.

## 6. Uso de Inteligencia Artificial
Se utilizó asistencia de IA generativa (Gemini) para estructurar la integración modular de las piezas D4, D5 y D6 en un único script CLI con `data.table` y redactar la documentación. Todo el código fue auditado manualmente, corregido (incluyendo el manejo de comentarios y escalas mixtas en `tasas_mercado.csv` y la codificación numérica de `MEJOR_MODELO`) y verificado contra `Probar_mi_E3.R`. Los prompts principales y sus verificaciones se detallan en `prompts_E3.md`.