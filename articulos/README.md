# Código de los artículos

Cada artículo que usa datos del observatorio tiene su carpeta aquí (`articulos/<articulo>/`) con su código, sus
resultados agregados y un README. La regla es que **todo número de un manuscrito pueda regenerarse desde este
repositorio**.

## Regla de envío

1. **Una sola fuente de código.** El análisis se corre solo desde esta carpeta del repositorio. Los kits en
   Descargas y las sesiones de Claude sirven para probar, pero sus cambios se suben aquí (commit) antes de producir
   cifras para el manuscrito.
2. **Corrida limpia.** Cada corrida deja `resultados/PROCEDENCIA.json` con el commit, la versión de datos, R, los
   paquetes, la semilla, las réplicas y la huella de cada salida. Para el manuscrito solo vale una corrida con
   `"repositorio_limpio": true`. Si el script avisa de cambios sin guardar, primero commit y después se vuelve a correr.
3. **Resultados junto al código.** La carpeta `resultados/` de esa corrida se sube en el mismo commit o en el
   siguiente, sin editarla a mano.
4. **Etiqueta en cada envío.** Al enviar, reenviar tras una revisión o aceptar: etiqueta del commit con
   `<articulo>-<revista>-<etapa>`, por ejemplo `patologia-maxilar-medoral-aceptado`:

   ```
   git tag patologia-maxilar-medoral-aceptado
   git push origin patologia-maxilar-medoral-aceptado
   ```

5. **Cotejo antes de enviar.** Cada cifra del resumen, el texto, las tablas y los suplementarios se compara con
   `resultados/` de la corrida etiquetada. Los conteos y tasas principales se agregan como controles en
   `dictionaries/controles_publicaciones.csv`, para que la plataforma muestre que los reproduce.
6. **Bootstrap reproducible.** En código nuevo, `semilla_serie()` (de `procedencia.R`) antes de cada serie, para que
   el resultado de una serie no dependa de las que se calcularon antes. Los IC por bootstrap no se usan como
   controles: varían entre corridas aunque el método sea el mismo.

## Artículos

| Carpeta | Artículo | Estado | Etiqueta |
|---|---|---|---|
| `patologia_maxilar/` | Day-case surgery and the epidemiology of impacted teeth and jaw lesions in Chile, 2002-2025 | Aceptado, Med Oral Patol Oral Cir Bucal (dic 2026) | `patologia-maxilar-medoral-aceptado` |
