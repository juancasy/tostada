# tostada 0.0.0.9015

## Correcciones que pueden cambiar resultados

* `echelled(collapse = TRUE)`: el plegado era incorrecto si el espectro no empezaba en un múltiplo de `per`, y ensanchaba los picos si `per` no era múltiplo del paso en frecuencia. Ahora suma en bins fijos del espectro plegado. Devuelve siempre un `data.frame`.
* `s_sep()`: empareja los modos por su `n` y, en modelos con rotación, usa solo m = 0. Antes los emparejaba por posición y mezclaba valores de m.
* `l_sep()`: ya no depende del orden de los modos, y un modo que falta no produce una separación doble. Sin `L`, da siempre la media de las medianas de cada grado; antes, en los modelos sin columna `m`, daba la mediana. Un grado que no está en el modelo da un error en lugar de `NA`.
* `read_filou()`: lee la cabecera por nombres. En los archivos sin bloque de rotación (como `profile166.data.frq`) perdía los tres primeros modos y desplazaba los atributos (por ejemplo, `lmax` contenía una frecuencia).
* `read_sigspec()` y `read_graco()`: buscan dónde empiezan los datos. Antes saltaban siempre la primera línea, aunque fuera la primera frecuencia.

## Otras correcciones

* El paquete ya no necesita que se cargue antes `dplyr`, ni depende de él.
* `echelled()`: funcionan `collvar` y `norm`, que no hacían nada. El nuevo argumento `nbins` permite colapsar listas de frecuencias.
* `read_sigspec()`: funciona sin indicar `type` (por defecto, `"frequencies"`) y lee los archivos `m00000i.dat`.
* `read_gyre()`: añade la columna `n`, que necesitan `l_sep()`, `s_sep()` y `n_range()`.
* `read_graco(header = TRUE)`: lee la cabecera por nombres.
* `read_corot()`: no falla con tarjetas de la cabecera sin valor.
* `metalz()`: se detiene si Z no es válida; antes avisaba y seguía. La ayuda indica el helio primordial que usa de verdad (0.235).
* `n_range()`, `l_range()` y las demás muestran su resultado en la consola.
* Corregida la documentación de unidades y logaritmos de `read_cestam()` y `read_losc()`.
* Tests y archivos de ejemplo en `inst/extdata`.
