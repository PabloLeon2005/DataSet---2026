package services

import models.{PeliculaCruda, PeliculaLimpia, PeliculaValidada, ResultadoLote}
import utils.Validaciones

/** Compone las reglas de `Validaciones` para limpiar una película o un lote. */
object Limpieza {

  /** Una columna anidada inválida no descarta la película: pasa a None y deja una advertencia. */
  private def anularSiInvalido(
      resultado: Either[String, Option[String]]
  ): (Option[String], List[String]) =
    resultado.fold(error => (None, List(error)), valor => (valor, Nil))

  def limpiarPelicula(c: PeliculaCruda): Either[List[String], PeliculaValidada] = {
    val idR      = Validaciones.parsearEnteroPositivo("id", c.id)
    val adultR   = Validaciones.parsearBooleano("adult", c.adult)
    val imdbR    = Validaciones.validarImdbId(c.imdbId)
    val statusR  = Validaciones.normalizarStatus(c.status)
    val fechaR   = Validaciones.parsearFecha(c.releaseDate)
    val runtimeR = Validaciones.parsearRuntime(c.runtime)
    val budgetR  = Validaciones.parsearMonto("budget", c.budget)
    val revenueR = Validaciones.parsearMonto("revenue", c.revenue)
    val popR     = Validaciones.parsearDecimalNoNegativo("popularity", c.popularity)
    val votoR    = Validaciones.parsearVoteAverage(c.voteAverage)
    val cuentaR  = Validaciones.parsearEnteroNoNegativo("vote_count", c.voteCount)

    // Todos los errores fatales juntos, para reportarlos de una vez.
    val errores = List[Either[String, Any]](
      idR, adultR, imdbR, statusR, fechaR, runtimeR, budgetR, revenueR, popR, votoR, cuentaR
    ).collect { case Left(error) => error }

    val (genres, advGenres)   = anularSiInvalido(Validaciones.validarEstructuraAnidada("genres", c.genres))
    val (cast, advCast)       = anularSiInvalido(Validaciones.validarEstructuraAnidada("cast", c.cast))
    val (crew, advCrew)       = anularSiInvalido(Validaciones.validarEstructuraAnidada("crew", c.crew))
    val (ratings, advRatings) = anularSiInvalido(Validaciones.normalizarRatings(c.ratings))
    val advertencias          = advGenres ++ advCast ++ advCrew ++ advRatings

    val construida = for {
      id      <- idR
      adult   <- adultR
      imdb    <- imdbR
      status  <- statusR
      fecha   <- fechaR
      runtime <- runtimeR
      budget  <- budgetR
      revenue <- revenueR
      pop     <- popR
      voto    <- votoR
      cuenta  <- cuentaR
    } yield PeliculaValidada(
      PeliculaLimpia(
        id, adult, imdb, status, fecha, runtime, budget, revenue,
        pop, voto, cuenta, genres, cast, crew, ratings
      ),
      advertencias
    )

    construida.left.map(_ => errores)
  }

  /** Cantidad de columnas anidadas utilizables; sirve para elegir entre duplicados del mismo id. */
  def completitud(v: PeliculaValidada): Int = {
    val p = v.pelicula
    List(p.genres, p.cast, p.crew, p.ratings).count(_.isDefined)
  }

  def limpiarLote(crudas: List[PeliculaCruda]): ResultadoLote = {
    val resultados = crudas.map(c => (c.id.trim, limpiarPelicula(c)))
    val validas = resultados.collect { case (_, Right(v)) => v }
    val rechazadas = resultados.collect { case (id, Left(errores)) => (id, errores) }
    val (unicas, descartados) =
      Validaciones.deduplicarPorId(validas)(_.pelicula.id)(completitud)
    ResultadoLote(unicas, rechazadas, descartados)
  }
}
