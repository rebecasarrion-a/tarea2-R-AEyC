# TAREA 2
# Proyecto de AEyC
# Perfil musical universitario de los grados de Ciencia de datos e inteligencia artificial y Biotecnología


# LIMPIEZA DE LA BASE DE DATOS

# Cargamos las librerías.
library(dplyr)
library(naniar)
library(ggplot2)


# IMPORTACIÓN DE LA BASE DE DATOS

musica <- read.table(
  "musica.csv",
  header = TRUE,
  sep = ";"
)

# Visualizamos la estructura de la base de datos.
str(musica)

# Visualizamos las variables.
glimpse(musica)

# Número de filas y columnas.
dim(musica)


# RENOMBRAR LAS VARIABLES

# Asignamos nombres más cortos a las variables para facilitar su utilización en los análisis.

musica <- musica %>% rename(
  marca_temporal = Marca.temporal,
  edad = X1...Cuál.es.tu.edad.,
  anios_universidad = X2...Cuántos.años.llevas.en.la.universidad..incluyendo.el.actual..,
  grado = X3...Qué.grado.universitario.estás.estudiando.,
  genero = X4..Género.con.el.que.te.identificas.,
  nacionalidad = X5...Cuál.es.tu.nacionalidad.,
  genero_musical = X6...Cuál.es.el.género.musical.que.más.escuchas.,
  horas_diarias = X7...Cuántas.horas.diarias.escuchas.música.aproximadamente.,
  dias_semanales = X8...Cuántos.días.a.la.semana.escuchas.música.de.forma.habitual.,
  num_aplicaciones = X9...Cuántas.aplicaciones.dedicadas.a.la.música..reproductores.como.Spotify..identificadores.tipo.Shazam..etc...tienes.en.tu.teléfono.,
  suscripcion = X10...Estás.suscrito.a.a.alguna.plataforma.de.música.de.pago.,
  plataforma = X11...Cuál.es.tu.plataforma.principal.,
  num_idiomas = X12...En.cuántos.idiomas.distintos.sueles.escuchar.música.,
  idioma = X13...Cuál.es.el.idioma.predominante.en.la.música.que.escuchas.,
  popularidad = X14...Qué.tan.popular.crees.que.es.el.género.que.más.escuchas.,
  asistencia = X15...Has.asistido.a.algún.concierto.o.festival.en.el.último.año.,
  satisfaccion = X16..Si.tú.respuesta.es..Sí...nivel.de.satisfacción.general.con.los.eventos.musicales.a.los.que.has.asistido.,
  merchandising = X17...Sueles.comprar.productos.o.merchandising.de.tus.artistas.favoritos.,
  gasto_anual = X18...Cuánto.dinero.estimas.que.gastas.al.año.en.música..suscripciones..entradas..ropa.merch..,
  predisposicion = X19...Qué.tan.dispuesto.a.estás.a.escuchar.música.de.estilos.nuevos.para.ti.,
  num_artistas = X20...A.cuántos.artistas.o.grupos.musicales.dirías.que.sigues.activamente.
)

# Comprobamos los nuevos nombres de las variables.
glimpse(musica)


# REVISIÓN DE LAS VARIABLES

# Observamos los distintos valores de las variables y contamos cuántas veces aparece cada respuesta.

musica %>% count(edad)
musica %>% count(anios_universidad)
musica %>% count(grado)
musica %>% count(genero)
musica %>% count(nacionalidad)
musica %>% count(genero_musical)
musica %>% count(horas_diarias)
musica %>% count(dias_semanales)
musica %>% count(num_aplicaciones)
musica %>% count(suscripcion)
musica %>% count(plataforma)
musica %>% count(num_idiomas)
musica %>% count(idioma)
musica %>% count(popularidad)
musica %>% count(asistencia)
musica %>% count(satisfaccion)
musica %>% count(merchandising)
musica %>% count(gasto_anual)
musica %>% count(predisposicion)
musica %>% count(num_artistas)


# DETECCIÓN DE ENCUESTAS DUPLICADAS

# Contamos las encuestas completamente duplicadas.
nrow(musica[duplicated(musica),])

# Contamos las encuestas duplicadas sin considerar la marca temporal.
nrow(musica[duplicated(musica[, -1]),])

# CONCLUSIÓN:
# No se han detectado encuestas duplicadas, ni considerando ni excluyendo la marca temporal.
# Por tanto, no eliminamos ninguna encuesta por duplicidad.

#_________________

# *TRANSFORMACIÓN PREVIA DE LA VARIABLE EDAD*

# Transformamos la edad en una variable numérica para poder operar con ella.

musica <- musica %>%
  mutate(edad = recode(edad,
                       "17 años" = 17,
                       "18 años" = 18,
                       "19 años" = 19,
                       "20 años" = 20,
                       "21 años" = 21,
                       "22 años" = 22,
                       "23 años" = 23))

# Comprobamos la modificación.
musica %>% count(edad)

#_________________


# DETECCIÓN DE RESPUESTAS INCOHERENTES

# 1. Comprobamos la relación entre la asistencia a conciertos con el nivel de satisfacción.
# La satisfacción era una pregunta condicionada a quiénes asistieron a conciertos.

musica %>% count(asistencia, satisfaccion)

# Revisamos las respuestas de quienes no han asistido a conciertos durante el último año.

musica %>%
  filter(asistencia == "No") %>%
  select(asistencia, satisfaccion)

# 2. Comprobamos la relación entre la suscripción de pago y la plataforma musical principal.
# La plataforma musical principal era una pregunta condicionada a quiénes pagan una suscripción a ella.

musica %>% count(suscripcion, plataforma)

# Revisamos las respuestas de quienes no tienen una suscripción de pago.

musica %>%
  filter(suscripcion == "No") %>%
  select(suscripcion, plataforma)

# 3. Comprobamos la relación entre el grado universitario y los años que lleva el estudiante en la universidad.
# En el grado de Ciencia de Datos e Inteligencia Artificial sus estudiantes pueden llevar un máximo de 3 años estudiando.

musica %>% count(grado, anios_universidad)

# Revisamos las respuestas que superan los 3 años para comprobar a qué grado pertenecen.

musica %>%
  filter(anios_universidad > 3) %>%
  select(grado, edad, anios_universidad)

# 4. Comprobamos la coherencia entre la edad del estudiante y los años que lleva en la universidad.
# Calculamos la edad aproximada de inicio y establecemos los 17 años como edad mínima razonable de referencia
# para detectar posibles respuestas incoherentes.

musica %>%
  mutate(edad_inicio = edad - anios_universidad + 1) %>%
  select(grado, edad, anios_universidad, edad_inicio) %>%
  filter(edad_inicio < 17)

  # LIMPIEZA Y RECODIFICACIÓN DE LAS VARIABLES

    # ___ Variable: satisfaccion ___

# Debido a la configuración inicial del formulario, todas las preguntas eran obligatorias, incluso las condicionadas.
# Por ello, 12 personas que no asistieron a conciertos respondieron a la pregunta de satisfacción.
# Sustituimos estas valoraciones por NA, conservando el resto de las respuestas de cada encuestado.

musica <- musica %>%
  mutate(satisfaccion = ifelse(asistencia == "No",
                               NA, satisfaccion))

# Comprobamos la modificación.
musica %>% count(asistencia, satisfaccion)

    # ___ Variable: nacionalidad ___

# Unificamos las distintas formas de expresar una misma nacionalidad y corregimos los espacios.

musica <- musica %>%
  mutate(nacionalidad = recode(nacionalidad,
                               "Espanyola" = "Española",
                               "España" = "Española",
                               "Español" = "Española",
                               "Española " = "Española",
                               "españa" = "Española",
                               "española" = "Española",
                               "Español " = "Española",
                               "españa " = "Española",
                               "Colombia" = "Colombiana",
                               "colombiana" = "Colombiana",
                               "Marroquí " = "Marroquí"))

# Comprobamos la modificación.
musica %>% count(nacionalidad)

# Para las respuestas no válidas de nacionalidad,
# sustituimos por NA aquellas respuestas que no permiten
# identificar la nacionalidad del encuestado.

musica <- musica %>%
  mutate(nacionalidad = ifelse(nacionalidad %in%
                                 c("Española", "China",
                                   "Colombiana", "Marroquí",
                                   "Argentina"),
                               nacionalidad, NA))

# Comprobamos la modificación.
musica %>% count(nacionalidad)

    # ___ Variables: gastos anuales ___

# Transformamos las respuestas de texto en valores numéricos para realizar el análisis cuantitativo.

musica <- musica %>%
  mutate(gasto_anual = recode(gasto_anual,
                              "0€" = 0,
                              "50€" = 50,
                              "100€" = 100,
                              "200€" = 200,
                              "300€" = 300,
                              "500€" = 500))

# Comprobamos la modificación.
musica %>% count(gasto_anual)

    # ___ Variable: genero musical ___

# Unificamos las respuestas de Rap que presentan diferencias en los espacios.

musica <- musica %>%
  mutate(genero_musical = recode(genero_musical,
                                 "Rap " = "Rap"))

# Comprobamos la modificación.
musica %>% count(genero_musical)

    # ___ Variable: idioma ___

# Unificamos el formato de escritura de los idiomas.

musica <- musica %>%
  mutate(idioma = recode(idioma,
                         "italiano" = "Italiano",
                         "valenciano" = "Valenciano"))

# Comprobamos la modificación.
musica %>% count(idioma)

    # ___ Variable: genero ___

# La respuesta "Asexual" hace referencia a la orientación sexual y no permite identificar el género del encuestado.
# Sustituimos esta respuesta por NA.

musica <- musica %>%
  mutate(genero = ifelse(genero == "Asexual",
                         NA, genero))

# Comprobamos la modificación.
musica %>% count(genero)

    # ___ Variable: plataforma ___

# Debido a la configuración inicial del formulario, todas las preguntas eran obligatorias, incluso las condicionadas.
# La pregunta sobre la plataforma principal estaba dirigida únicamente a los encuestados con una suscripción de pago.
# Sustituimos por NA las respuestas de quienes no tienen una suscripción, conservando el resto de la encuesta.

musica <- musica %>%
  mutate(plataforma = ifelse(suscripcion == "No",
                             NA, plataforma))

# Comprobamos la modificación.
musica %>% count(suscripcion, plataforma)

    # ___ Variable: horas diarias ___

# El formulario permitía seleccionar varias opciones.
# Para las respuestas con varios valores consecutivos, utilizamos su media como estimación de las horas diarias.
# Transformamos las respuestas en valores numéricos.

musica <- musica %>%
  mutate(horas_diarias = recode(horas_diarias,
                                "0" = 0,
                                "1" = 1,
                                "2" = 2,
                                "3" = 3,
                                "4" = 4,
                                "5" = 5,
                                "6" = 6,
                                "7" = 7,
                                "8" = 8,
                                "1, 2" = 1.5,
                                "2, 3" = 2.5,
                                "3, 4" = 3.5,
                                "3, 4, 5" = 4,
                                "4, 5" = 4.5,
                                "4, 5, 6" = 5,
                                ", 4" = 4,
                                " " = 4))

# Explicación " " = 4 :
# Detectamos una respuesta que contiene únicamente un espacio en blanco en el CSV.
# Consultamos el formulario original y comprobamos que su valor era de 4 horas diarias.
# Recuperamos dicho valor durante la recodificación.

# Comprobamos la modificación.
musica %>% count(horas_diarias)

# Comprobamos que no quedan datos faltantes.
n_miss(musica$horas_diarias)

    # ___ Variable: dias semanales ___

# El formulario permitía seleccionar varias opciones.
# Para las respuestas múltiples, conservamos el mayor valor seleccionado, manteniendo el carácter discreto de la variable.
# Transformamos las respuestas en valores numéricos.

musica <- musica %>%
  mutate(dias_semanales = recode(dias_semanales,
                                 "0" = 0,
                                 "1" = 1,
                                 "2" = 2,
                                 "3" = 3,
                                 "4" = 4,
                                 "5" = 5,
                                 "6" = 6,
                                 "7" = 7,
                                 "3, 4" = 4,
                                 "5, 6" = 6,
                                 "6, 7" = 7))

# Comprobamos la modificación.
musica %>% count(dias_semanales)

  # ____ Variable: anios_universidad ___

# El grado de Ciencia de Datos e IA comenzó en el curso 2024-2025, por lo que,
# actualmente los estudiantes pueden llevar un máximo de 3 años en el grado.
# Sustituimos por NA las respuestas que superan este límite.

musica <- musica %>%
  mutate(anios_universidad = ifelse(
    grado == "Ciencia de Datos e Inteligencia Artificial" &
      anios_universidad > 3,
    NA, anios_universidad))

# Establecemos como criterio de depuración una edad aproximada de inicio en la universidad de al menos 17 años.
# Sustituimos por NA las respuestas que incumplen este criterio.

musica <- musica %>%
  mutate(anios_universidad = ifelse(
    edad - anios_universidad + 1 < 17,
    NA, anios_universidad))

# Comprobamos la modificación.
musica %>% count(anios_universidad)

# Comprobamos el número de datos faltantes.
n_miss(musica$anios_universidad)

  # ___ VARIABLES CUALITATIVAS ORDINALES ___
  # popularidad, satisfaccion, predisposicion

# Son variables cualitativas ordinales, ya que sus respuestas representan niveles ordenados del 1 al 5.

# Definimos los niveles de las variables.
niveles <- c(1, 2, 3, 4, 5)

# Transformamos las variables en factores ordenados.

musica$popularidad <- factor(musica$popularidad,
                             levels = niveles,
                             ordered = TRUE)

musica$satisfaccion <- factor(musica$satisfaccion,
                              levels = niveles,
                              ordered = TRUE)

musica$predisposicion <- factor(musica$predisposicion,
                                levels = niveles,
                                ordered = TRUE)

# Comprobamos la modificación.
musica %>% count(popularidad)
musica %>% count(satisfaccion)
musica %>% count(predisposicion)


# COMPROBACIÓN DE LA ESTRUCTURA FINAL

# Comprobamos los tipos de datos de las variables.
str(musica)

# Comprobamos las dimensiones de la base de datos.
dim(musica)


# ESTUDIO DE DATOS FALTANTES

# Número total de datos faltantes.
n_miss(musica)

# Número de datos faltantes en cada encuesta.
n_miss_row(musica)

# Número de datos no faltantes en cada encuesta.
n_complete_row(musica)

# Proporción de datos faltantes.
prop_miss(musica)

# Número y porcentaje de datos faltantes por variable.
miss_var_summary(musica)

# Representación gráfica de los datos faltantes por variable.
gg_miss_var(musica)

# CONCLUSIÓN:
# Se han detectado 68 datos faltantes, que representan aproximadamente el 4,50 % del total de datos.
# De las 72 encuestas, 48 contienen algún dato faltante y 24 no contienen ninguno.

# De los 68 datos faltantes,
# 58 corresponden a preguntas condicionadas (plataforma y satisfaccion)
# y 10 a respuestas invalidadas durante la limpieza.

# Decidimos conservar los NA sin realizar una imputación de valores ni eliminar encuestas completas.
# En cada análisis estadístico utilizaremos las observaciones válidas de las variables estudiadas.