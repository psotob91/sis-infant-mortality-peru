# Factibilidad de ampliar los años de la ENDES (2009-2024)

*Fecha: 30 de noviembre de 2026. Es un estudio de factibilidad: no cambia el análisis principal
(2016-2022) ni la decisión F2-19, que sigue pendiente. No se estimó ningún efecto con años
nuevos.*

## Datos usados

- **Fuente.** Zips oficiales del INEI de 2009-2015 y 2023-2024 (módulos de REC0111, REC21,
  REC41 y REC42) tomados del catálogo `pe-inei-vault` (solo lectura).
- **Respaldo.** Se copiaron 36 zips a `boveda/datos/inei_zips/<año>/`, con sha256 igual al de
  `manifests/data.csv` del catálogo, y se añadieron 36 filas a `boveda/MANIFIESTO.csv`.
- **Extracción.** Los `.SAV` se extrajeron a `analysis_v2/data/feasibility_raw/`, que está fuera
  de git.
- **2016-2022.** Se leen de `boveda/datos/raw`, que es idéntico a los zips del INEI.
- **Scripts.** `analysis_v2/feasibility/00_copy_extract.R`, `01_counts.R`, `02_projection.R` y
  `03_codebook_checks.R`.
- **Salidas.** `results_v2/feasibility/*.csv`.
- **No se descargó nada.**

## 1. Conteos por año (insumo de potencia)

Selección igual a v2 hasta la exposición:
- último nacido vivo con 12 meses cumplidos o menos en la entrevista;
- entrevista completa;
- madre de 15 años o más;
- lengua materna no extranjera;
- solo SIS o ningún seguro.

Archivo: `counts_by_year.csv`, que también tiene las tasas ponderadas por 1000 y los
conglomerados por año. Control: 2016-2022 suma 23 268 niños, igual que la muestra v2.

| Año | Niños | Solo SIS | Sin seguro | % SIS (pond.) | Neonatales SIS | Neonatales sin seguro | < 12 m SIS | < 12 m sin seguro |
|---|---|---|---|---|---|---|---|---|
| 2009 | 1 927 | 1 092 | 835 | 53,3 | 11 | 11 | 18 | 18 |
| 2010 | 1 581 | 1 209 | 372 | 73,4 | 11 | 6 | 19 | 7 |
| 2011 | 1 537 | 1 127 | 410 | 68,6 | 18 | 1 | 27 | 2 |
| 2012 | 1 619 | 1 064 | 555 | 66,2 | 13 | 6 | 16 | 9 |
| 2013 | 1 438 | 1 132 | 306 | 75,8 | 9 | 3 | 18 | 6 |
| 2014 | 1 614 | 1 326 | 288 | 81,1 | 17 | 2 | 26 | 2 |
| 2015 | 3 553 | 2 965 | 588 | 81,3 | 28 | 3 | 37 | 4 |
| 2016 | 3 144 | 2 703 | 441 | 84,3 | 18 | 1 | 27 | 2 |
| 2017 | 3 533 | 2 935 | 598 | 80,1 | 23 | 2 | 36 | 3 |
| 2018 | 3 414 | 2 723 | 691 | 76,0 | 12 | 2 | 21 | 4 |
| 2019 | 3 322 | 2 633 | 689 | 76,4 | 16 | 2 | 25 | 3 |
| 2020 | 2 455 | 2 078 | 377 | 80,8 | 14 | 4 | 18 | 5 |
| 2021 | 3 684 | 3 252 | 432 | 86,2 | 14 | 7 | 22 | 8 |
| 2022 | 3 716 | 3 418 | 298 | 90,5 | 17 | 0 | 22 | 1 |
| 2023 | 3 544 | 3 328 | 216 | 92,2 | 14 | 2 | 21 | 3 |
| 2024 | 3 294 | 3 154 | 140 | 95,5 | 11 | 1 | 18 | 1 |
| **2009-2024** | **43 375** | **36 139** | **7 236** | | **246** | **53** | **371** | **78** |

Lo esencial: **el grupo sin seguro es el cuello de botella**. Aporta de 0 a 11 muertes neonatales
por año y se achica con el tiempo: en 2024 el 95,5 % (ponderado) tiene SIS. 2009-2014 tienen
la mitad de muestra por año, pero muchos más niños sin seguro.

## 2. ¿Significan lo mismo V481G y V481D-X en todos los años?

Sí, según las etiquetas de variable de cada `.SAV` y el diccionario de datos del INEI de cada
año (`codebook_checks.csv`). V481G es «Tipo de seguro de salud: seguro integral de salud» (o
«Health insurance type: integral health insurance») en los 16 años. V481D (privado), V481E
(EsSalud/IPSS), V481F (FF.AA./Policía) y V481X (otro) conservan su definición. V481A-C existen
en el diccionario, pero vienen vacías.

| Año | Diccionario (dentro del zip copiado a la bóveda) | Página(s) de V481D-X |
|---|---|---|
| 2009 | 238-Modulo70.zip: `Diccionario2009.pdf` | 138-139 (definición); 149 (códigos 0 = No, 1 = Sí) |
| 2010 | 260-Modulo70.zip: `Diccionario ENDES 2010.pdf` | 72-73 |
| 2011 | 290-Modulo70.zip: `Diccionario2011.pdf` | 74 |
| 2012 | 323-Modulo70.zip: `Diccionario 2012.pdf` | 87 |
| 2013 | 407-Modulo70.zip: `Diccionario.pdf` | 69-70 |
| 2014 | 441-Modulo70.zip: `Diccionario Individual.pdf` | 52 |
| 2015 | 504-Modulo70.zip: `DICCIONARIO DE DATOS MUJER 2015.pdf` | 47 |
| 2023 | 910-Modulo1634.zip: `Diccionario - REC42.pdf` | 7 |
| 2024 | 968-Modulo1634.zip: `Diccionario - REC42.pdf` | 7-8 |

Cambios encontrados:
- **V481H cambia de redacción, no de concepto.** «Proveedor de seguro de salud» (2009-2018) pasa a
  «entidad prestadora de salud» (2019-2024): son las EPS en ambos casos.
- **Lengua materna (V131) cambia de lista de códigos.** En 2009-2016: 1 castellano, 2 quechua,
  3 aimara, 4 otra lengua nativa, 5 extranjera. En 2017-2024: 1 quechua, 2 aimara, 3-9 lenguas
  originarias, 10 castellano, 11-12 extranjeras. El conteo usa la lista de cada año.
- **Riqueza (V191) cambia de escala.** Es ×100 000 hasta 2017 y unitaria desde 2018. Al usar el
  percentil dentro de cada ronda (F2-13), no afecta.

Lo que no verifiqué: en los cuestionarios individuales no ubiqué la pregunta de afiliación de la
mujer. Es probable que provenga del cuestionario del hogar, pero no lo comprobé. La equivalencia
se apoya en los diccionarios y en las etiquetas de los datos.

## 3. Proyección de precisión (es una proyección, no un resultado)

`precision_projection.csv`. Método:
- SE(log RR) ≈ k × √(1/d₀ + 1/d₁), con d₀ y d₁ las muertes sin ponderar de cada grupo.
- k se calibra para reproducir el error estándar observado en el análisis actual (escenario a,
  imputación múltiple con bootstrap de diseño): k ≈ 1,59 en la neonatal y 1,71 a 12 meses.
- Supone que el efecto de diseño, la ponderación y el ajuste por puntaje no cambian con los años
  añadidos. Para 2009-2014 es optimista: hay menos conglomerados por año y otro régimen de
  afiliación.

| Escenario | Muertes neonatales sin seguro / SIS | SE log RR neonatal | Razón límite sup./inf. del IC 95 % | Cambio de SE vs. (a) | SE log RR 12 m | Cambio de SE vs. (a) |
|---|---|---|---|---|---|---|
| (a) 2016-2022 (actual) | 18 / 114 | 0,40 | 4,9 | — | 0,36 | — |
| (b) 2009-2022 | 50 / 221 | 0,25 | 2,7 | −38 % | 0,22 | −39 % |
| (c) 2009-2024 | 53 / 246 | 0,24 | 2,6 | −40 % | 0,21 | −41 % |
| (d) 2015-2024 | 24 / 167 | 0,35 | 3,9 | −14 % | 0,31 | −13 % |
| (d') 2014-2024 | 26 / 184 | 0,33 | 3,7 | −17 % | 0,30 | −16 % |

Casi toda la ganancia viene de 2009-2014: ahí hay 32 de las 53 muertes neonatales sin seguro del
periodo completo.

## 4. Contexto de política y cómo tratarlo (decisión F2-20, sembrada; sin aplicar)

Hay al menos tres regímenes de afiliación:
- **2009-2014:** el SIS subsidiado se asigna por focalización de pobreza (SISFOH).
- **Diciembre de 2013:** el DL 1164 amplía el SIS subsidiado a gestantes hasta el puerperio y a niños
  de 0 a 5 años sin otro seguro. El DS 305-2014-EF fija la entrada gradual de los menores:
  menores de 3 años desde enero de 2015 y menores de 5 desde 2016.
- **Noviembre de 2019:** el SIS se extiende a toda la población no asegurada.

Las fechas se verificaron con una búsqueda web; para citarlas conviene el texto oficial de El
Peruano. Fuentes: [El Peruano, DL 1164](https://busquedas.elperuano.pe/dispositivo/NL/1025182-4)
y [MEF, DS 305-2014-EF](https://www.mef.gob.pe/es/por-instrumento/decreto-supremo/11969-decreto-supremo-n-305-2014-ef/file).

**Propuesta (F2-20):**
- Análisis por época, sin agrupar.
- Principal: 2015-2024, con 2014 como sensibilidad y 2015-2019 separado de 2020-2024.
- La época 2009-2014 va aparte, como análisis secundario.

**Alternativa:** agrupar 2009-2024 con la época en el puntaje y una interacción tratamiento ×
época.

La tarjeta del tracker explica qué se gana y qué se pierde con cada opción, y la dirección del
sesgo: antes de 2014 la confusión residual por pobreza empuja hacia un daño aparente del SIS;
después de 2019, quienes siguen sin seguro son un grupo muy seleccionado, con dirección
incierta.

## 5. Regla para la varianza (decisión F2-21, sembrada; sin aplicar)

M-estimación (más Rubin si hay imputación) solo si se cumplen las tres condiciones:
- al menos 50 muertes neonatales en el grupo sin seguro;
- asimetría del log RR bootstrap menor de 0,3;
- errores estándar sándwich y bootstrap que difieren en menos de 10 %.

Si falla alguna, se usa el bootstrap de diseño. El umbral de 50 es una regla práctica, no una
simulación. Alternativa: bootstrap siempre. Con los conteos proyectados, solo los escenarios
que incluyen 2009-2014 llegan a unas 50 muertes neonatales sin seguro. En el análisis actual la
asimetría es ≈ 0,7, así que la regla elegiría bootstrap.

## 6. Qué habría que descargar para el modelo completo

El modelo v2 usa `v502` (estado civil) y `v731` (trabajo de la mujer), que están en RE516171.
Faltan en el catálogo los años 2009-2015 y 2023-2024
(`downloads_needed.csv`):

| Año | Encuesta | Módulo | URL |
|---|---|---|---|
| 2009 | 238 | 71* | `.../SPSS/238-Modulo71.zip` |
| 2010 | 260 | 71* | `.../SPSS/260-Modulo71.zip` |
| 2011 | 290 | 71* | `.../SPSS/290-Modulo71.zip` |
| 2012 | 323 | 71* | `.../SPSS/323-Modulo71.zip` |
| 2013 | 407 | 71 | `.../SPSS/407-Modulo71.zip` |
| 2014 | 441 | 71 | `.../SPSS/441-Modulo71.zip` |
| 2015 | 504 | 71 | `.../SPSS/504-Modulo71.zip` |
| 2023 | 910 | 1635 | `.../SPSS/910-Modulo1635.zip` |
| 2024 | 968 | 1635 | `.../SPSS/968-Modulo1635.zip` |

\* `config/portal_modules.csv` del catálogo empieza en 2013. El código 71 de 2009-2012 es una
suposición por analogía con los módulos 64-70, que tienen los mismos códigos desde 2009. Hay
que confirmarlo en el portal antes de bajar.

**Flujo.** La descarga la decide y la hace el investigador en el catálogo:
1. Añadir las filas a `config/fetch_plan.csv`, o regenerarlo con `scripts/build_fetch_plan.R`.
2. Correr, desde la raíz de `pe-inei-endes`:

   ```
   Rscript scripts/fetch.R --years=2009,2010,2011,2012,2013,2014,2015,2023,2024
   ```

   `fetch.R` muestra `LEGAL.md`, nunca sobrescribe y registra el sha256 en `manifests/data.csv`.
3. Después, copiarlos a la bóveda del proyecto con `00_copy_extract.R`, ampliado a RE516171.

No falta ningún otro módulo: REC0111, REC21, REC41 y REC42 ya están todos los años.
