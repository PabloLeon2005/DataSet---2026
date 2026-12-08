package app

import java.time.LocalDate

import models.{Esquema, EstadoPelicula}
import services.{Limpieza, Registros}
import utils.Validaciones

/** Casos de prueba puros: cada uno es (descripción, ¿se cumple?). Sin cargar el CSV de 450 MB. */
object Pruebas {

  private val genresValido     = "[{'id': 16, 'name': 'Animation'}, {'id': 35, 'name': 'Comedy'}]"
  private val genresTruncado   = "[{'id': 16, 'name': 'Animation'}, {'id': 35, 'na"
  private val ratingObjeto     = """{"userId":1,"rating":4.0,"timestamp":964982703}"""
  private val ratingTruncado   = """[{"userId":1,"rating":4.0,"timestamp":9649"""
  private val apostrofeEnNombre = """[{'id': 1, 'name': "Ocean's Eleven"}]"""

  /** Construye una línea CSV de 28 columnas a partir de valores por columna. */
  private def linea(valores: Map[String, String]): String =
    Esquema.columnas.map(c => valores.getOrElse(c, "")).mkString(Esquema.separador.toString)

  private val baseValida: Map[String, String] = Map(
    "adult" -> "False", "budget" -> "30000000", "id" -> "862", "imdb_id" -> "tt0114709",
    "popularity" -> "21.946943", "release_date" -> "1995-10-30", "revenue" -> "373554033",
    "runtime" -> "81", "status" -> "Released", "video" -> "False",
    "vote_average" -> "7.7", "vote_count" -> "5415", "genres" -> genresValido,
    "cast" -> "[]", "crew" -> "[]", "ratings" -> ratingObjeto
  )

  // Película 159849: dos versiones; la segunda trae `crew` truncado.
  private val versionCompleta  = linea(baseValida ++ Map("id" -> "159849"))
  private val versionTruncada  = linea(baseValida ++ Map("id" -> "159849", "crew" -> "[{'id': 7, 'na"))

  private val registroRoto = List(
    linea(baseValida ++ Map("id" -> "1", "overview" -> "Primera parte del resumen")).split(";", -1)
      .take(10).mkString(";"), // línea 1: llega hasta `overview`
    "segunda línea del resumen sin comillas;" +
      linea(baseValida ++ Map("id" -> "1")).split(";", -1).drop(10).mkString(";") // resto del registro
  )

  private def crudaDe(valores: Map[String, String]) =
    Registros.dividirCampos(linea(valores), Esquema.columnas).flatMap(Registros.aPeliculaCruda)

  val casos: List[(String, Boolean)] = List(
    // R01 limpiarTexto
    "limpiarTexto: relleno de espacios -> None" -> Validaciones.limpiarTexto("      ").isEmpty,
    "limpiarTexto: recorta espacios" -> (Validaciones.limpiarTexto("  Toy Story   ") == Some("Toy Story")),
    // R02 enteros y decimales
    "parsearEnteroPositivo: 862" -> (Validaciones.parsearEnteroPositivo("id", "862") == Right(862)),
    "parsearEnteroPositivo: 'abc'" -> Validaciones.parsearEnteroPositivo("id", "abc").isLeft,
    "parsearEnteroPositivo: 0" -> Validaciones.parsearEnteroPositivo("id", "0").isLeft,
    "parsearEnteroNoNegativo: 0 válido" -> (Validaciones.parsearEnteroNoNegativo("vote_count", "0") == Right(0)),
    "parsearEnteroNoNegativo: -1" -> Validaciones.parsearEnteroNoNegativo("vote_count", "-1").isLeft,
    "parsearDecimalNoNegativo: 21.94" -> (Validaciones.parsearDecimalNoNegativo("popularity", "21.94") == Right(21.94)),
    "parsearDecimalNoNegativo: NaN" -> Validaciones.parsearDecimalNoNegativo("popularity", "NaN").isLeft,
    "parsearVoteAverage: 7.7" -> (Validaciones.parsearVoteAverage("7.7") == Right(7.7)),
    "parsearVoteAverage: 11" -> Validaciones.parsearVoteAverage("11").isLeft,
    // R03 ceros como desconocido
    "parsearRuntime: 81" -> (Validaciones.parsearRuntime("81") == Right(Some(81))),
    "parsearRuntime: 0 -> None" -> (Validaciones.parsearRuntime("0") == Right(None)),
    "parsearRuntime: vacío -> None" -> (Validaciones.parsearRuntime("   ") == Right(None)),
    "parsearRuntime: -5" -> Validaciones.parsearRuntime("-5").isLeft,
    "parsearMonto: 0 -> None" -> (Validaciones.parsearMonto("budget", "0") == Right(None)),
    "parsearMonto: 30000000" -> (Validaciones.parsearMonto("budget", "30000000") == Right(Some(30000000L))),
    "parsearMonto: negativo" -> Validaciones.parsearMonto("revenue", "-100").isLeft,
    // R04 fechas
    "parsearFecha: 1995-10-30" -> (Validaciones.parsearFecha("1995-10-30") == Right(Some(LocalDate.of(1995, 10, 30)))),
    "parsearFecha: vacía -> None" -> (Validaciones.parsearFecha("          ") == Right(None)),
    "parsearFecha: 1995-13-45" -> Validaciones.parsearFecha("1995-13-45").isLeft,
    // R05 booleanos
    "parsearBooleano: False" -> (Validaciones.parsearBooleano("adult", "False") == Right(false)),
    "parsearBooleano: 'Si'" -> Validaciones.parsearBooleano("adult", "Si").isLeft,
    // R06 imdb_id
    "validarImdbId: tt0114709" -> (Validaciones.validarImdbId("tt0114709") == Right(Some("tt0114709"))),
    "validarImdbId: vacío -> None" -> (Validaciones.validarImdbId("         ") == Right(None)),
    "validarImdbId: sin prefijo" -> Validaciones.validarImdbId("0114709").isLeft,
    // R07 status
    "normalizarStatus: Released" -> (Validaciones.normalizarStatus("Released ") == Right(Some(EstadoPelicula.Released))),
    "normalizarStatus: 'Post Pro'" -> (Validaciones.normalizarStatus("Post Pro") == Right(Some(EstadoPelicula.PostProduction))),
    "normalizarStatus: 'In Produ'" -> (Validaciones.normalizarStatus("In Produ") == Right(Some(EstadoPelicula.InProduction))),
    "normalizarStatus: vacío -> None" -> (Validaciones.normalizarStatus("   ") == Right(None)),
    "normalizarStatus: 'Xyzzy'" -> Validaciones.normalizarStatus("Xyzzy").isLeft,
    // R08 estructuras anidadas
    "validarEstructuraAnidada: genres completo" -> (Validaciones.validarEstructuraAnidada("genres", genresValido) == Right(Some(genresValido))),
    "validarEstructuraAnidada: apóstrofo en comillas dobles" -> Validaciones.validarEstructuraAnidada("keywords", apostrofeEnNombre).isRight,
    "validarEstructuraAnidada: genres truncado" -> Validaciones.validarEstructuraAnidada("genres", genresTruncado).isLeft,
    "validarEstructuraAnidada: vacío -> None" -> (Validaciones.validarEstructuraAnidada("cast", "     ") == Right(None)),
    // R09 ratings
    "normalizarRatings: objeto -> lista" -> (Validaciones.normalizarRatings(ratingObjeto) == Right(Some(s"[$ratingObjeto]"))),
    "normalizarRatings: lista se conserva" -> (Validaciones.normalizarRatings(s"[$ratingObjeto]") == Right(Some(s"[$ratingObjeto]"))),
    "normalizarRatings: truncado" -> Validaciones.normalizarRatings(ratingTruncado).isLeft,
    // R10 deduplicación
    "deduplicarPorId: conserva la más completa" -> {
      val lote = Limpieza.limpiarLote(
        List(versionTruncada, versionCompleta, versionCompleta).flatMap(l =>
          Registros.dividirCampos(l, Esquema.columnas).flatMap(Registros.aPeliculaCruda).toOption
        )
      )
      lote.validas.size == 1 && lote.duplicadosDescartados == 2 &&
      lote.validas.headOption.exists(_.pelicula.crew.isDefined)
    },
    // Registros
    "reensamblar: unir registro partido en 2 líneas" -> {
      val unidos = Registros.reensamblar(LazyList.from(registroRoto), Esquema.columnas.size).toList
      unidos.size == 1 && Registros.dividirCampos(unidos.head, Esquema.columnas).isRight
    },
    "reensamblar: registros normales no se tocan" -> {
      val l1 = linea(baseValida); val l2 = linea(baseValida ++ Map("id" -> "2"))
      Registros.reensamblar(LazyList(l1, l2), Esquema.columnas.size).toList == List(l1, l2)
    },
    // Composición
    "limpiarPelicula: fila válida" -> crudaDe(baseValida).toOption.exists(c => Limpieza.limpiarPelicula(c).isRight),
    "limpiarPelicula: acumula errores" -> {
      val mala = baseValida ++ Map("id" -> "x", "release_date" -> "2000-99-99", "vote_average" -> "42")
      crudaDe(mala).toOption.map(Limpieza.limpiarPelicula).exists(_.left.exists(_.size == 3))
    },
    "limpiarPelicula: JSON truncado -> advertencia, no rechazo" -> {
      crudaDe(baseValida ++ Map("genres" -> genresTruncado)).toOption
        .map(Limpieza.limpiarPelicula)
        .exists(_.exists(v => v.pelicula.genres.isEmpty && v.advertencias.size == 1))
    }
  )
}
