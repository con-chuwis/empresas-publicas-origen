# empresas-publicas-origen

Cifras y gráficos reproducibles, en R, del artículo de Con Chuwis
[El Estado gana con las empresas que nacionalizó y pierde con las que creó](https://conchuwis.com/empresas-publicas-cerrar/).

**Informe:** [`informe/metodologia.html`](informe/metodologia.html) (descárgalo o clona el repositorio y ábrelo en el navegador).

El artículo compara las empresas públicas del nivel central de Bolivia según de dónde vienen: las históricas, las que el
Estado nacionalizó entre 2006 y 2014, las filiales nuevas de las corporaciones, las que reemplazaron a un privado y las
que creó desde cero. Mide lo que cada una gana o pierde con su negocio (su **resultado operativo**, antes de intereses,
impuestos y otros ingresos) con los balances que publica la OFEP:

- En 2025, las 19 nacionalizadas ganaron Bs 1.960 millones con su operación y las 25 creadas desde cero perdieron Bs 2.121
  millones.
- De 2015 a 2025, en bolivianos de 2025, la suma de las nacionalizadas no bajó de cero ningún año (Bs 27.544 millones en
  total) y la de las creadas desde cero no subió de cero ninguno (−12.857 millones).
- Los seis cierres que anunció el Gobierno el 2 de diciembre de 2026 perdieron Bs 76 millones con su operación, el 2,9 %
  de lo que perdieron las empresas públicas en rojo.

El código baja los datos de su origen, guarda cada archivo con su sha256, calcula, dibuja los cuatro gráficos del
artículo en versión estática y compara cada cifra con la publicada: con los mismos archivos, **las 47 cifras del texto
coinciden**.

## Correrlo

Requisitos: R 4.1 o más (probado con 4.6.0) y [Quarto](https://quarto.org) 1.4 o más para el informe.

```bash
git clone https://github.com/con-chuwis/empresas-publicas-origen.git
cd empresas-publicas-origen
Rscript -e 'install.packages("renv"); renv::restore()'   # las versiones exactas de renv.lock
# o, sin renv: install.packages(c("curl", "digest", "ggplot2", "knitr", "ragg", "readxl", "rmarkdown", "systemfonts", "testthat"))

Rscript run.R --sin-red          # con los archivos de datos/crudo/: lo que se ve en el informe
Rscript run.R                    # baja de nuevo el reporte de la OFEP y el IPC del INE, y recalcula
Rscript -e 'testthat::test_dir("tests/testthat")'   # pruebas (sin red)
```

Opciones de `run.R`: `--sin-red` y `--sin-informe`. Las descargas van con las cabeceras de un navegador común, con una
pausa entre peticiones. Si una fuente cambió, el archivo nuevo se guarda y se anota en el manifiesto con su sha256.

## Qué hay

| Ruta | Qué |
|---|---|
| `run.R` | Punto de entrada: bajar → verificar sha256 → calcular → tablas y figuras → concordancia → informe |
| `R/red.R` | Descargas y manifiesto de archivos originales con sha256 |
| `R/fuentes.R` | Dónde está cada fuente (OFEP e INE) y cómo se baja |
| `R/ofep.R` | Lectura del reporte de la OFEP: balances (hoja Reporte-Financiero) y las tres hojas de créditos |
| `R/ipc.R` | IPC del INE (cuadro 1.1), promedio anual y paso a bolivianos de 2025 |
| `R/catalogo.R` | Catálogo de empresas, los cinco orígenes, rubros y la lista de cierres |
| `R/calculo.R` | Último balance de cada empresa, resultado operativo, créditos del BCB y del FINPRO, serie por origen |
| `R/cifras.R` | Las cifras del artículo, cada una con su clave |
| `R/concordancia.R` | Comparación con las cifras publicadas y tolerancia declarada |
| `R/figuras.R`, `R/formato.R` | Las cuatro figuras (ggplot2) y el formato de números en español |
| `datos/crudo/` | Archivos originales: `ofep/` (XLSX de la OFEP) e `ine/` (IPC); `fuentes.csv` con url, fecha de captura y sha256 |
| `datos/curado/` | `empresas.csv` (las 67 empresas: qué hace, rubro, nivel, origen, año, norma y gobierno de creación, enlace a la fuente) y `cierres_2026-12-02.csv` (los seis cierres anunciados y su fuente) |
| `datos/referencia/` | Las cifras del artículo (`cifras_articulo.csv`: como se publicaron y el valor con que se calcularon) y el sha256 de los archivos originales de ese cálculo (`crudos.csv`) |
| `salida/` | `empresas.csv` (una fila por empresa, último balance), `origenes.csv` (serie 2015-2025 por origen, Bs de 2025), `ipc_anual.csv`, `creditos_bcb_finpro.csv`, `cifras.csv`, `concordancia.csv` |
| `salida/figuras/` | `rubros-empresas.png`, `origen-empresas.png`, `origen-anios.png`, `perdidas-y-cierres.png` |
| `informe/metodologia.qmd` | El informe (fuente) y `informe/metodologia.html`, su versión renderizada |
| `tests/testthat/` | Pruebas: descargas y manifiesto, lectura de la OFEP y del IPC, orígenes y concordancia |

## Método, en corto

- **Origen**: cada empresa está en uno de cinco grupos según el catálogo (`datos/curado/empresas.csv`), armado con la
  Gaceta Oficial, la Ley 466 y los sitios de las empresas.
- **Resultado operativo** (`CAL_UTILIDAD_OPERATIVA` de la OFEP), no la utilidad final, que puede incluir transferencias
  del Tesoro. Incluye la depreciación, que la OFEP no publica por empresa: no es el "déficit operativo" en el sentido de
  caja, que la deja fuera.
- **Ventas de EPCORO**: registra como otros ingresos lo que le vende en oro al Banco Central; se cuentan como ventas.
- **Último balance** de cada empresa (2025; B-Agro, 2024). Entel Bolivia SAC, sin balance desde 2020, queda fuera.
- **Sin las cuatro matrices** (YPFB, ENDE, COMIBOL y Entel) al comparar orígenes: su balance incluye parte de lo de sus
  filiales.
- **Serie 2015-2025** en bolivianos de 2025 con el IPC promedio de cada año (INE). Cada año suma a las empresas que
  existían.
- **Créditos** del BCB y del FINPRO: desembolsado, capital pagado y cuotas de mayo a diciembre de 2026, de las hojas de
  créditos de la OFEP (la de vencidos viene en millones; las otras, en bolivianos).

## Concordancia

Tolerancia declarada: media unidad de la cifra publicada (0,5 para "Bs 618 millones"; 0,05 para "2,9 %"). Una cifra
coincide si la diferencia con el valor de referencia no pasa de esa tolerancia y si, redondeada como en el texto, es lo
publicado. Resultado: 47 de 47. 46 son iguales a la diezmilésima; el crédito a las nacionalizadas da 1.107,9 aquí y
1.108,0 en el cálculo original, por un doble redondeo de este último (se explica en el informe); las dos versiones se
publican como "Bs 1.108 millones". La comparación solo es estricta si los archivos de `datos/crudo/` son los mismos con
que se calculó el artículo (`datos/referencia/crudos.csv`); con datos más nuevos, la prueba se salta y avisa.

## Correcciones

- **5 de diciembre de 2026.** El resultado operativo se presentaba como "déficit operativo" cuando es negativo; incluye la
  depreciación, que pesa sobre todo en Mi Teleférico. EPCORO figuraba como empresa que "nunca vendió": sus ventas de oro
  al Banco Central van en otros ingresos. Cambian el catálogo, `R/calculo.R`, el informe y la figura de orígenes; las
  cifras del artículo no cambian (la corrección del artículo está a su pie).

## Licencia

El código, bajo [MIT](LICENSE). El informe, los textos, los datos curados y derivados y las figuras, bajo
[CC BY 4.0](LICENSE-datos). Fuentes: Oficina Técnica para el Fortalecimiento de la Empresa Pública (OFEP), "Reporte
Centralizador Anual" (septiembre de 2026, <https://www.ofep.gob.bo/sites/default/files/2026-09/Reporte%20OFEP.xlsx>);
Instituto Nacional de Estadística (INE), IPC, serie histórica empalmada
(<https://www.ine.gob.bo/index.php/serie-historica-empalmada/>); Gaceta Oficial de Bolivia (normas de creación); ABI
(anuncio de cierres del 2 de diciembre de 2026).
