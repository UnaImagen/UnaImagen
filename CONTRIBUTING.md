# ¿Cómo contribuir con "Una Imagen"?

En primer lugar, muchas gracias por contribuir con "Una Imagen". 
Somos un proyecto colectivo con el objetivo de visualizar información sobre Uruguay.
Los lineamientos a continuación son una guía para colaborar, no son reglas. 

#### Contenido

[Código de conducta](#Código-de-conducta)

[¿Qué debo saber antes de empezar?](#Qué-debo-saber-antes-de-empezar)

[¿Cómo puedo contribuir?](#Cómo-puedo-contribuir)

[Publicar un artículo nuevo con R y Hugo](#publicar-un-artículo-nuevo-con-r-y-hugo)

[Te necesitamos](#Te-necesitamos)


## Código de conducta

Este proyecto y todos los que participan de el deben cumplir con el [Código de Conducta](CODE_OF_CONDUCT.md). Al participar, se espera que usted cumpla con este código.
Cualquier comportamiento o contenido inapropiado debe ser reportado a [leandro.zipitria@gmail.com](mailto:leandro.zipitria@gmail.com).


## ¿Qué debo saber antes de empezar?

"Una Imagen" es un proyecto colaborativo sin fines de lucro. El objetivo es visualizar información sobre Uruguay de forma amigable y fácil de entender.
Cada uno de los colaboradores elige el tipo de información que quiere presentar y la forma de hacerlo. La idea general es que la misma sea autocontenida.
Todos los códigos de las páginas así como de las bases de datos están disponibles.

1. Todas las bases son públicas y abiertas. Las mismas las puedes descargar de los organismos o páginas institucionales citadas en los post correspondientes. Adicionalmente, intentamos que todas esten disponibles en la carpeta [DataBases](https://github.com/UnaImagen/UnaImagen/tree/master/DataBases). Las bases de datos que no se encuentran allí es por que son demasiado grandes para subirlas a GitHub. No dudes en solicitarlas a [daniel.czarnievicz@gmail.com](mailto:daniel.czarnievicz@gmail.com) o [leandro.zipitria@gmail.com](mailto:leandro.zipitria@gmail.com).

1. Dentro de la carpeta [DataBases](https://github.com/UnaImagen/UnaImagen/tree/master/DataBases) cada base tiene su propia carpeta. Allí podrás encontrar tanto los datos como los archivos de pre-procesado de los datos.

1. Todas las entradas del blog están disponibles en la carpeta [/content/post](https://github.com/UnaImagen/UnaImagen/tree/master/content/post). Cuando los post contienen Apps, las mismas tienen su propio repositorio dentro de la organización, los cuales también son libres y abiertos.

Por tanto, en todo momento se puede visualizar qué hizo el autor del post para crear la visualización (qué bases utilizó y de dónde las obtuvo, cómo las procesó, y qué tipo de mapa utilizó).


## ¿Cómo puedo contribuir?

Hay múltiples formas de contribuir. Si bien cada autor pone su mayor esfuerzo en que el trabajo quede de la mejor manera, los errores son posibles y de distintos tipos.
Aquí les presentamos una lista de las posibles colaboraciones.
Es importante notar que tu mismo puedes bajar la información y realizar los cambios. **¡Tu colaboración es muy importante!**

1. **Correcciones**. La forma más fácil es contactar al autor, en los siguientes casos:  
    - Errores de tipeo.  
    - La información presentada no es correcta.  
    - El código utilizado no es claro.  
    
    _Procedimiento_. La forma más sencilla es contactarnos a través del correo [unaimagen.uy@gmail.com](mailto:unaimagen.uy@gmail.com?subject=[Una%20Imagen]%20Corrección%20a%20página). En particular, le pedimos que:
    - Indique el nombre del post que requiere corrección.
    - Sea específico con relación al problema detectado (redacción, información, código, etc.).
    - Detalle de la forma más precisa posible la corrección propuesta.

2. **Modificaciones**. En estos casos, lo mejor es que **tú mismo** hagas los cambios! La información debe estar disponible para realizarlo.
    - La información se puede presentar de forma diferente.
    - Se quiere agregar otras variables a la figura.
    
    _Procedimiento_. En estos casos, lo mejor es ir a la página principal del proyecto ["Una Imagen"](https://github.com/UnaImagen/UnaImagen) en Github y presionar el botón "Clone or download" que aparece en color verde a la derecha. Ello permite bajar en formato .zip todas las carpetas para realizar las modificaciones.
    Una alternativa, si ya eres usuario de Github, es copiar todo el proyecto a tu propio repositorio. Ello se logra presionando el botón "Fork" que está arriba a la derecha de la página principal del proyecto.
  
3. **Contribuciones**. ¿Tienes ideas para nuevas figuras/mapas/cuadros? ¡Pues adelante! La plataforma está pensada para que puedas utilizarla.
    - Nuevas presentaciones de información existente.
    - Incorporar información a páginas ya existentes.
    - Diseñar nuevas páginas.
    
La mejor forma es contactarnos a través del correo [unaimagen.uy@gmail.com](mailto:unaimagen.uy@gmail.com?Subject=[Una%20Imagen]%20Quiero%20colaborar%20con%20UnaImagen). En el correo te pedimos que:
* nos indiques tu disposición a colaborar
* hagas un breve detalle de la colaboración que pretendes realizar (ej.: actualizar datos, crear nuevos cuadros) 
* nos indiques tu nombre de usuario de Github para poder agregarte.
    
La información que solicitamos es simplemente para llevar un registro de los compromisos asumidos por los colaboradores. Salvo que se violen las disposiciones del [Código de Conducta](CODE_OF_CONDUCT.md), no hay restricciones al ingreso.

## Publicar un artículo nuevo con R y Hugo

Generá cada artículo por separado con R y revisá lo que produjo antes de incorporarlo al sitio. Hugo publica el HTML y los recursos aprobados que están versionados. El punto de entrada histórico de blogdown en `index.Rmd` queda disponible para consultar.

### Preparar la fuente y los insumos

- Elegí un `slug` que no exista. Guardá el script R y los insumos pequeños del artículo en `DataBases/<slug>/`, o junto a la fuente de análisis si el artículo se escribe en R Markdown. Registrá el origen, fecha, licencia y versión de los datos. Para un insumo descargable, registrá la URL y el SHA-256 del archivo utilizado. Indicá expresamente si los datos o las geometrías son sintéticos.
- Hacé que el script reciba dos argumentos, la ruta al insumo y el directorio de salida. Usá rutas explícitas y una semilla si el cálculo es aleatorio. Registrá las versiones de R y de los paquetes con `sessionInfo()`, además del locale, la fuente tipográfica y las dependencias de sistema que afecten el resultado. Si usás R Markdown, registrá también knitr, rmarkdown y Pandoc, y limitá el render a la fuente del artículo.
- Para un artículo sencillo, R base alcanza. Leé el CSV con `read.csv()`, calculá la tabla y las series una sola vez, generá el PNG con `png(type = "cairo")` y cerrá el dispositivo con `dev.off()`. Escribí un fragmento HTML UTF-8 con front matter de Hugo (`title`, `author`, `date`, `slug` y `draft: true`) y un resumen seguido de `<!--more-->`. Usá `content/post/<slug>.html` para el fragmento y `static/articulos/<slug>/` para sus recursos. En el HTML, el PNG se referencia como `/articulos/<slug>/<archivo>.png`.

### Generar y compilar en un directorio externo

Desde la raíz del repositorio, indicá las rutas de tu script y de su insumo. El ejemplo supone que el script escribe únicamente el HTML y los recursos de su artículo bajo el directorio que recibe.

```sh
set -eu
script="$PWD/DataBases/<slug>/generar.R"
insumo="$PWD/DataBases/<slug>/datos.csv"
prueba=$(mktemp -d)
export LC_ALL=C.UTF-8 TZ=UTC
export XDG_CACHE_HOME="$prueba/system-cache"
mkdir -p "$prueba/referencia" "$prueba/candidato" "$XDG_CACHE_HOME"
git archive HEAD > "$prueba/fuente.tar"
tar -xf "$prueba/fuente.tar" -C "$prueba/referencia"
tar -xf "$prueba/fuente.tar" -C "$prueba/candidato"

R --vanilla --slave --file="$script" --args "$insumo" "$prueba/candidato"

for variante in referencia candidato; do
  HUGO_RESOURCEDIR="$prueba/recursos-$variante" hugo --source "$prueba/$variante" \
    --minify --buildDrafts --noBuildLock \
    --destination "$prueba/public-$variante" --cacheDir "$prueba/cache-$variante"
  (
    cd "$prueba/public-$variante"
    find . -type f -print0 | sort -z | xargs -0 sha256sum
  ) > "$prueba/$variante.sha256"
done
diff -u "$prueba/referencia.sha256" "$prueba/candidato.sha256"
```

Usá la versión de Hugo extended fijada en [.github/workflows/hugo.yml](.github/workflows/hugo.yml). El `diff` del piloto debe mostrar las rutas nuevas y los cambios de navegación e índices que provoca añadir un artículo. Repetí la prueba en otro directorio limpio. Compará la tabla, las series, las propiedades y coordenadas del mapa y los hashes de los recursos. Si cambian los metadatos o el formato, justificá la diferencia por separado.

Para inspeccionar el resultado en el navegador sin resolver imágenes contra producción, hacé otra compilación con URL local. Usá la salida anterior para comparar los hashes y esta para la revisión visual.

```sh
HUGO_RESOURCEDIR="$prueba/recursos-vista" hugo --source "$prueba/candidato" \
  --baseURL http://127.0.0.1:18780/ --minify --buildDrafts --noBuildLock \
  --destination "$prueba/public-vista" --cacheDir "$prueba/cache-vista"
python3 -m http.server 18780 --bind 127.0.0.1 --directory "$prueba/public-vista"
```

Abrí la ruta de tu artículo bajo esa dirección. Detené el servidor con Ctrl+C al terminar.

### Visualizaciones, accesibilidad y revisión

- Construí la tabla, el gráfico estático y las visualizaciones interactivas a partir de los mismos resultados de R. El piloto pasó los valores y los polígonos como GeoJSON en un bloque `script type="application/json"`. Un script del artículo lee ese bloque con `JSON.parse`, llama a `Plotly.newPlot` con las series y agrega los polígonos a `L.map` mediante `L.geoJSON`. Leaflet recibe coordenadas en orden longitud, latitud. El mapa de prueba usa geometrías sintéticas y funciona sin teselas.
- Cuando las versiones existentes sean compatibles y estén revisadas, referencialas **solo en el artículo que las necesita**. En el piloto, después de `<!--more-->`, el HTML usa `/rmarkdown-libs/plotly-main/plotly-latest.min.js`, `/rmarkdown-libs/leaflet/leaflet.css` y `/rmarkdown-libs/leaflet/leaflet.js`. El tema aporta jQuery. Si un render exporta archivos a `rmarkdown-libs/`, inspeccioná ese árbol antes de copiar nada. Compará rutas, versiones y hashes con los recursos existentes y evitá reemplazar o duplicar bibliotecas compartidas. Si el artículo necesita otra biblioteca o una versión incompatible, revisá ese cambio por separado antes de promoverlo.
- Poné un título y encabezados a la tabla, y un texto alternativo al gráfico estático. Nombrá las regiones del gráfico y del mapa con encabezados visibles. Ofrecé los valores también en texto o en una tabla accesible. Usá texto en los popups (`textContent` en lugar de HTML interpolado) y serializá de forma segura cualquier valor que vaya a JavaScript o HTML. El piloto solo interpola etiquetas de una letra y números finitos que el script valida.
- Abrí la compilación local en escritorio y móvil. Comprobá que la imagen responde al ancho, que los datos coinciden, que los tooltips, descarga, zoom y etiquetas funcionan, y que se puede operar el zoom por teclado. En la pestaña Red, verificá que el artículo carga una vez cada recurso esperado, que la portada no los carga y que no hay errores de recursos del sitio. Revisá también la consola. La tabla complementa las visualizaciones para quien no pueda usar sus controles.

### Incorporar solo lo revisado

Compará el inventario y verificá que los contenidos, datos y recursos anteriores conserven sus hashes. Al incorporar el artículo, pueden cambiar listados, navegación al artículo anterior o siguiente, feeds y sitemap. Copiá al checkout únicamente la fuente, los insumos aprobados, el HTML de ese artículo y sus recursos propios. Los archivos en `static/` son públicos al desplegar la rama, incluso si el artículo está marcado como borrador. Revisá `git status --short` y `git diff --check`. Cuando esté listo para revisión editorial, ajustá el estado de borrador en la fuente y volvé a generar solo ese artículo. En el PR incluí el comando, las versiones, los insumos y las pruebas. GitHub Actions comprueba la compilación con Hugo.

El piloto de esta receta se ejecutó dos veces desde copias limpias en Debian 13 con R 4.5.0 y sus paquetes base, Cairo 1.18.4, libpng 1.6.48, Fontconfig 2.15.0 y Hugo 0.172.3 extended. Usó los archivos existentes de Plotly.js 4.3.1, Leaflet 1.3.1+HEAD.ba6f97f y jQuery 3.8.0. La fuente `sans` se resolvió a OpenAI Sans en el entorno de prueba. Pandoc 3.1.11.1 estaba disponible y la generación directa del fragmento HTML no lo necesitó. Las dos salidas, incluido el PNG, tuvieron los mismos hashes. Se probaron los resultados en Chromium 156 a 1280 y 390 px con Playwright 1.62.1. El piloto y sus datos quedaron fuera del repositorio.

## Te necesitamos

La plataforma está disponible. Queremos que tu la utilices. También queremos que nos ayudes a expandirla. Uruguay tiene mucha información útil para la toma de decisiones.
Sin embargo, esta no está fácilmente disponible. Y aunque lo estuviera, siempre es más útil **una imagen que mil palabras**.
