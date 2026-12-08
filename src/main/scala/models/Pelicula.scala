package models

import java.time.LocalDate

/** Fila tal como llega del CSV: todo texto, sin interpretar (puede traer relleno de espacios). */
final case class PeliculaCruda(
    id: String,
    adult: String,
    imdbId: String,
    status: String,
    releaseDate: String,
    runtime: String,
    budget: String,
    revenue: String,
    popularity: String,
    voteAverage: String,
    voteCount: String,
    genres: String,
    cast: String,
    crew: String,
    ratings: String
)

/** Película ya validada. `None` significa "dato desconocido", nunca un cero ficticio. */
final case class PeliculaLimpia(
    id: Int,
    adult: Boolean,
    imdbId: Option[String],
    status: Option[EstadoPelicula],
    releaseDate: Option[LocalDate],
    runtimeMin: Option[Int],
    budget: Option[Long],
    revenue: Option[Long],
    popularity: Double,
    voteAverage: Double,
    voteCount: Int,
    genres: Option[String],
    cast: Option[String],
    crew: Option[String],
    ratings: Option[String] // siempre como lista JSON `[...]`
)

/** Película válida más las advertencias no fatales (por ejemplo, JSON truncado puesto en `None`). */
final case class PeliculaValidada(pelicula: PeliculaLimpia, advertencias: List[String])

/** Resultado de limpiar un lote: válidas únicas, rechazadas (id, errores) y duplicados descartados. */
final case class ResultadoLote(
    validas: List[PeliculaValidada],
    rechazadas: List[(String, List[String])],
    duplicadosDescartados: Int
)
