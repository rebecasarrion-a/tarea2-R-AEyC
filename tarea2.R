# TAREA 2
# Proyecto de AEyC
# Perfil musical universitario de los grados de Ciencia de datos e inteligencia artifical y Biotecnología


# LIMPIEZA DE LA BASE DE DATOS

# Cargamos las librerías
library(dplyr)
library(naniar)
library(ggplot2)


# IMPORTACIÓN DE LA BASE DE DATOS

musica <- read.table(
  "musica.csv",
  header = TRUE,
  sep = ";"
)

  #Especificamos la codificación UTF-8 para conservar las tildes, las eñes y los símbolos de la encuesta.

# Visualizamos la estructura de la base de datos
str(musica)

# Visualizamos las variables
glimpse(musica)

# Número de filas y columnas
dim(musica)


# RENOMBRAR LAS VARIABLES

# Asignamos nombres más cortos a las variables para facilitar su utilización en los análisis.

musica <- musica %>% rename(
  marca_temporal = Marca.temporal,
  edad = X1...Cuál.es.tu.edad.,
  curso = X2...Cuántos.años.llevas.en.la.universidad..incluyendo.el.actual..,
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

# Comprobamos los nuevos nombres de las variables
glimpse(musica)


# REVISIÓN DE LAS VARIABLES

# Observamos los distintos valores de las variables y contamos cuántas veces aparece cada respuesta.

musica %>% count(edad)
musica %>% count(curso)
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

# Contamos las encuestas completamente duplicadas
nrow(musica[duplicated(musica),])

# Visualizamos las encuestas posiblemente duplicadas
nrow(musica[duplicated(musica[, -1]),])

# CONCLUSIÓN:
# No se han detectado encuestas duplicadas,
# ni considerando ni excluyendo la marca temporal.
# Por tanto, no eliminamos ninguna encuesta por duplicidad.