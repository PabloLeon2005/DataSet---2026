package services

import java.util.regex.Pattern
import scala.annotation.tailrec

import models.{Esquema, PeliculaCruda}

/**
 * Reensambla líneas físicas en registros lógicos.
 * Motivo: 7 películas traen saltos de línea sin comillas dentro de `overview` (17 líneas físicas).
 * Un parser RFC-4180 no puede repararlo (no hay comillas que lo delimiten); por eso la regla es
 * estructural: un registro termina cuando acumula `columnas - 1` separadores.
 */
object Registros {

  private def contarSeparadores(linea: String): Int =
    linea.count(_ == Esquema.separador)

  @tailrec
  private def tomarRegistro(
      restante: LazyList[String],
      separadoresFaltantes: Int,
      acumulado: Vector[String] = Vector.empty
  ): (Vector[String], LazyList[String]) =
    restante.headOption match {
      case None => (acumulado, LazyList.empty)
      case Some(linea) =>
        val faltan = separadoresFaltantes - contarSeparadores(linea)
        if (faltan <= 0) (acumulado :+ linea, restante.tail)
        else tomarRegistro(restante.tail, faltan, acumulado :+ linea)
    }

  /** Une las líneas de un mismo registro con un espacio. No retiene la cabeza de la secuencia. */
  def reensamblar(lineas: LazyList[String], columnas: Int): LazyList[String] =
    LazyList.unfold(lineas.filter(_.nonEmpty)) { restante =>
      restante.headOption.map { _ =>
        val (fragmentos, resto) = tomarRegistro(restante, columnas - 1)
        (fragmentos.mkString(" "), resto)
      }
    }

  /** Asocia cada campo con su columna; falla si el número de campos no coincide. */
  def dividirCampos(registro: String, cabecera: List[String]): Either[String, Map[String, String]] = {
    val campos = registro.split(Pattern.quote(Esquema.separador.toString), -1).toList
    Either.cond(
      campos.size == cabecera.size,
      cabecera.zip(campos).toMap,
      s"registro con ${campos.size} campos; se esperaban ${cabecera.size}"
    )
  }

  /** Extrae de las 28 columnas las que usa PFR-01. */
  def aPeliculaCruda(campos: Map[String, String]): Either[String, PeliculaCruda] = {
    def col(nombre: String): Either[String, String] =
      campos.get(nombre).toRight(s"columna ausente: $nombre")

    for {
      id          <- col("id")
      adult       <- col("adult")
      imdbId      <- col("imdb_id")
      status      <- col("status")
      releaseDate <- col("release_date")
      runtime     <- col("runtime")
      budget      <- col("budget")
      revenue     <- col("revenue")
      popularity  <- col("popularity")
      voteAverage <- col("vote_average")
      voteCount   <- col("vote_count")
      genres      <- col("genres")
      cast        <- col("cast")
      crew        <- col("crew")
      ratings     <- col("ratings")
    } yield PeliculaCruda(
      id, adult, imdbId, status, releaseDate, runtime, budget, revenue,
      popularity, voteAverage, voteCount, genres, cast, crew, ratings
    )
  }
}
