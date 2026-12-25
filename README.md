<p align="center">
  <img src="docs/images/banner.svg" alt="Mapa de Nacionalidades" width="900"/>
</p>

<h1 align="center">Mapa de Nacionalidades</h1>

<p align="center">
  <a href="https://github.com/GeiserX/secciones-nacionalidades/actions/workflows/ci.yml"><img src="https://img.shields.io/github/actions/workflow/status/GeiserX/secciones-nacionalidades/ci.yml?label=CI" alt="CI"></a>
  <a href="https://github.com/GeiserX/secciones-nacionalidades/blob/main/LICENSE"><img src="https://img.shields.io/github/license/GeiserX/secciones-nacionalidades" alt="License"></a>
  <a href="https://nacionalidades.geiser.cloud"><img src="https://img.shields.io/badge/abrir-nacionalidades.geiser.cloud-2a78d6" alt="Abrir la aplicación"></a>
  <a href="https://github.com/GeiserX/secciones-nacionalidades/stargazers"><img src="https://img.shields.io/github/stars/GeiserX/secciones-nacionalidades" alt="GitHub Stars"></a>
  <a href="https://github.com/GeiserX/awesome-spain#readme"><img src="https://img.shields.io/badge/listed%20on-awesome--spain-c60b1e?style=flat-square&logo=data:image/svg%2bxml;base64,PHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHdpZHRoPSIyMCIgaGVpZ2h0PSIxNCIgdmlld0JveD0iMCAwIDIwIDE0Ij48cmVjdCB3aWR0aD0iMjAiIGhlaWdodD0iMTQiIGZpbGw9IiNjNjBiMWUiLz48cmVjdCB5PSIzLjUiIHdpZHRoPSIyMCIgaGVpZ2h0PSI3IiBmaWxsPSIjZmZjNDAwIi8+PC9zdmc+&labelColor=ffc400" alt="listed on awesome-spain"></a>
</p>

<p align="center">
  <strong>Extranjeros en España por nacionalidad y sección censal, con datos del INE</strong>
</p>

---

**Mapa de Nacionalidades** muestra cuántas personas de cada nacionalidad viven en cada una de las más de 36.000 **secciones censales** de España, de 2012 a 2021, con datos abiertos del [Instituto Nacional de Estadística (INE)](https://www.ine.es/).

Es una aplicación antigua: la desarrollé hacia 2017 y la he renovado con IA.

**Ábrela en el navegador: https://nacionalidades.geiser.cloud** — sin instalar nada, también en el móvil. También hay aplicación para Android e iPhone, que funciona sin conexión.

## Buscamos probadores para Android

**Necesitamos tu ayuda.** Si te resulta útil Mapa de Nacionalidades, únete a la prueba de Google Play. Google solo nos deja publicar la aplicación cuando 12 personas llevan 14 días seguidos en la prueba.

1. Únete al [grupo de probadores](https://groups.google.com/g/geiserx-android-testers) con la cuenta de Google que usas en Play Store.
2. Abre la [página de la prueba](https://play.google.com/apps/testing/io.github.geiserx.foreigninsight) con esa misma cuenta y pulsa **Become a tester** (o su equivalente en español).
3. Descarga la aplicación desde el enlace a Google Play de esa página y no la desinstales hasta que termine la prueba.

Más detalles y ayuda: [incidencia #40](https://github.com/GeiserX/secciones-nacionalidades/issues/40).

## Funcionalidades

- **Mapa por secciones censales**: elige provincia, municipios, nacionalidad y sexo, en personas o en porcentaje de la población
- **Mi ubicación**: encuentra tu sección censal (la posición no sale del dispositivo)
- **Descarga KML y CSV**: marca secciones en el mapa y llévatelas a Google Earth o Google Maps, o descarga los datos de la vista en CSV
- **Municipios**: gráfico de todos los municipios de una provincia, con hombres y mujeres
- **España**: mapa por provincias y total nacional
- **Evolución**: serie 2012-2021 de España, de hasta 8 provincias o de hasta 8 municipios

## Capturas de pantalla

| Secciones censales | Municipios de una provincia |
|:---:|:---:|
| ![Mapa por secciones censales](docs/images/screenshots/census-sections-map.png) | ![Municipios de una provincia](docs/images/screenshots/province-chart.png) |

| España por provincias | Evolución 2012-2021 |
|:---:|:---:|
| ![Mapa de España](docs/images/screenshots/national-map.png) | ![Evolución](docs/images/screenshots/historic-data.png) |

> **Datos disponibles: 2012–2021.** El INE dejó de publicar la población por nacionalidad a nivel de sección censal a partir de 2022.

## Fuentes de datos

| Dato | Fuente |
|---|---|
| Población por sexo y nacionalidad en cada sección censal | INE, Estadística del Padrón Continuo: https://www.ine.es/dyngs/INEbase/es/operacion.htm?c=Estadistica_C&cid=1254736177012&menu=resultados&idp=1254734710990 |
| Contornos de las secciones censales, un fichero por año | INE, Datos Abiertos, Cartografía secciones censales: https://www.ine.es/dyngs/DAB/index.htm?cid=1389 |
| Mapa base | IGN Base, © Instituto Geográfico Nacional, CC BY 4.0 |

El INE cambió dos nombres de grupos a lo largo de la serie: «Total Africa» pasó a «Total África» en 2018, y en 2021 «Total Europa No Comunitaria» pasó a «Total Resto de Europa», que desde entonces incluye al Reino Unido. La aplicación usa los nombres de 2021 en todos los años.

## Cómo funciona

Es una web estática: no hay servidor. Los datos del INE se convierten una sola vez en ficheros pequeños (uno por provincia y año) que la página descarga según los necesita, y la misma web va dentro de las aplicaciones de Android e iOS.

```bash
npm ci
npm run dev      # http://localhost:5173
npm test
```

Cómo se regeneran los datos: [docs/development.md](docs/development.md).

## Herramientas y descuentos útiles

Si quieres servir tu propia copia del mapa, esto te puede servir:

- **[Hostinger VPS](https://www.hostinger.com/vps-hosting?REFERRALCODE=ZETQINFOOMAB)** — un servidor privado para servir tu propia copia de la web; hasta un 20 % de descuento en tu primer plan de 12 meses o más (código `ZETQINFOOMAB`).
- **[Railway](https://railway.com?referralCode=QfZlHJ)** — aloja la web desde Git sin tener que mantener un servidor; 20 $ de crédito al pasar a un plan de pago.
- **[CashPilot](https://github.com/GeiserX/CashPilot)** — otro proyecto del mismo autor: un panel autoalojado que pone a trabajar el hardware que tienes parado en casa.
- Más herramientas y descuentos de los proyectos de GeiserX: **[geiserx.github.io/referrals](https://geiserx.github.io/referrals/)**.

<sub>Algunos enlaces anteriores pueden ser enlaces de afiliado: si los usas, el autor puede recibir una pequeña comisión sin coste extra para ti, lo que ayuda a mantener este proyecto. Apoyo directo: [GitHub Sponsors](https://github.com/sponsors/geiserx) · [Buy Me a Coffee](https://www.buymeacoffee.com/geiser).</sub>

## Licencia

[GPL-3.0-or-later](LICENSE)
