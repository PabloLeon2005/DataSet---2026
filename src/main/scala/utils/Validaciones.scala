package utils

import java.time.LocalDate
import java.util.Locale
import scala.util.Try

import models.EstadoPelicula

/**
 * Reglas de limpieza y validación de `pi_movies_complete.csv`.
 * Todas las funciones son puras: no leen archivos, no imprimen y no lanzan excepciones.
 * Convención: Option = "puede faltar"; Either[String, T] = "puede ser inválido (con motivo)";
 * Try = solo para envolver conversiones que lanzan excepciones (toInt, LocalDate.parse, ...).
 */
object Validaciones {

  private val patronImdb = "^tt\\d+$".r
  private val anioMinimo = 1870
  private val anioMaximo = 2030
  private val longitudMinimaStatus = 4

  // ---------------------------------------------------------------------------
  // R01. Relleno de espacios (CHAR de ancho fijo) y nulos encubiertos
  // ---------------------------------------------------------------------------
  def limpiarTexto(valor: String): Option[String] =
    Option(valor).map(_.replace(' ', ' ').trim).filter(_.nonEmpty)

  // --- Utilidades privadas -----------------------------------------------------

  /** Convierte un texto con `convertir`; la excepción se captura con Try y pasa a Left. */
  private def aNumero[A](campo: String, valor: String, esperado: String)(
      convertir: String => A
  ): Either[String, A] =
    limpiarTexto(valor)
      .toRight(s"$campo: vacío")
      .flatMap(txt =>
        Try(convertir(txt)).toEither.left.map(_ => s"$campo: '$txt' no es $esperado")
      )

  /** Si el texto está vacío devuelve Right(None); si no, aplica la validación `f`. */
  private def opcionalSiVacio[A](valor: String)(
      f: => Either[String, A]
  ): Either[String, Option[A]] =
    limpiarTexto(valor).fold[Either[String, Option[A]]](Right(None))(_ => f.map(Some(_)))

  // ---------------------------------------------------------------------------
  // R02. Enteros y decimales (id, vote_count, popularity, vote_average)
  // ---------------------------------------------------------------------------
  def parsearEnteroPositivo(campo: String, valor: String): Either[String, Int] =
    aNumero(campo, valor, "un entero")(txt => BigDecimal(txt).toIntExact)
      .flatMap(n => Either.cond(n > 0, n, s"$campo: debe ser > 0 ($n)"))

  def parsearEnteroNoNegativo(campo: String, valor: String): Either[String, Int] =
    aNumero(campo, valor, "un entero")(txt => BigDecimal(txt).toIntExact)
      .flatMap(n => Either.cond(n >= 0, n, s"$campo: no puede ser negativo ($n)"))

  def parsearMontoNoNegativo(campo: String, valor: String): Either[String, Long] =
    aNumero(campo, valor, "un entero")(txt => BigDecimal(txt).toLongExact)
      .flatMap(n => Either.cond(n >= 0L, n, s"$campo: no puede ser negativo ($n)"))

  def parsearDecimalNoNegativo(campo: String, valor: String): Either[String, Double] =
    aNumero(campo, valor, "un decimal")(_.toDouble)
      .flatMap(d =>
        Either.cond(!d.isNaN && !d.isInfinity && d >= 0.0, d, s"$campo: debe ser finito y >= 0 ($d)")
      )

  def parsearVoteAverage(valor: String): Either[String, Double] =
    parsearDecimalNoNegativo("vote_average", valor)
      .flatMap(d => Either.cond(d <= 10.0, d, s"vote_average: fuera de [0, 10] ($d)"))

  // ---------------------------------------------------------------------------
  // R03. Ceros que significan "desconocido" (runtime, budget, revenue)
  // ---------------------------------------------------------------------------
  def parsearRuntime(valor: String): Either[String, Option[Int]] =
    opcionalSiVacio(valor)(parsearEnteroNoNegativo("runtime", valor)).map(_.filter(_ > 0))

  def parsearMonto(campo: String, valor: String): Either[String, Option[Long]] =
    opcionalSiVacio(valor)(parsearMontoNoNegativo(campo, valor)).map(_.filter(_ > 0L))

  // ---------------------------------------------------------------------------
  // R04. Fechas ISO (release_date)
  // ---------------------------------------------------------------------------
  def parsearFecha(valor: String): Either[String, Option[LocalDate]] =
    opcionalSiVacio(valor) {
      aNumero("release_date", valor, "una fecha ISO yyyy-MM-dd")(txt => LocalDate.parse(txt))
        .flatMap(f =>
          Either.cond(
            f.getYear >= anioMinimo && f.getYear <= anioMaximo,
            f,
            s"release_date: año fuera de $anioMinimo-$anioMaximo ($f)"
          )
        )
    }

  // ---------------------------------------------------------------------------
  // R05. Booleanos (adult, video)
  // ---------------------------------------------------------------------------
  def parsearBooleano(campo: String, valor: String): Either[String, Boolean] =
    limpiarTexto(valor).map(_.toLowerCase(Locale.ROOT)) match {
      case Some("true")  => Right(true)
      case Some("false") => Right(false)
      case Some(otro)    => Left(s"$campo: '$otro' no es True/False")
      case None          => Left(s"$campo: vacío")
    }

  // ---------------------------------------------------------------------------
  // R06. imdb_id con formato tt<dígitos>
  // ---------------------------------------------------------------------------
  def validarImdbId(valor: String): Either[String, Option[String]] =
    limpiarTexto(valor) match {
      case None                                 => Right(None)
      case Some(id) if patronImdb.matches(id)   => Right(Some(id))
      case Some(id)                             => Left(s"imdb_id: '$id' no cumple el formato tt<dígitos>")
    }

  // ---------------------------------------------------------------------------
  // R07. status truncado por el ancho fijo ('Post Pro', 'In Produ')
  // Se repara solo si el prefijo identifica un único estado del catálogo.
  // ---------------------------------------------------------------------------
  def normalizarStatus(valor: String): Either[String, Option[EstadoPelicula]] =
    limpiarTexto(valor) match {
      case None => Right(None)
      case Some(txt) if txt.length < longitudMinimaStatus =>
        Left(s"status: '$txt' es demasiado corto para reparar")
      case Some(txt) =>
        val prefijo = txt.toLowerCase(Locale.ROOT)
        EstadoPelicula.todos.filter(_.etiqueta.toLowerCase(Locale.ROOT).startsWith(prefijo)) match {
          case List(unico) => Right(Some(unico))
          case Nil         => Left(s"status: '$txt' no coincide con ningún estado")
          case varios      => Left(s"status: '$txt' es ambiguo (${varios.map(_.etiqueta).mkString(", ")})")
        }
    }

  // ---------------------------------------------------------------------------
  // R08. Columnas anidadas truncadas (JSON con comillas dobles o literal Python con comillas simples)
  // Se recorre el texto con un fold: pila de delimitadores [ { y estado de comillas.
  // ---------------------------------------------------------------------------
  private final case class EstadoLexico(
      pila: List[Char],
      comilla: Option[Char],
      escape: Boolean,
      desbalance: Boolean
  )

  private def avanzar(e: EstadoLexico, c: Char): EstadoLexico =
    if (e.escape) e.copy(escape = false)
    else
      e.comilla match {
        case Some(_) if c == '\\' => e.copy(escape = true)
        case Some(q) if c == q    => e.copy(comilla = None)
        case Some(_)              => e
        case None =>
          c match {
            case '\'' | '"' => e.copy(comilla = Some(c))
            case '[' | '{'  => e.copy(pila = c :: e.pila)
            case ']' | '}' =>
              e.pila match {
                case abre :: resto if (abre == '[' && c == ']') || (abre == '{' && c == '}') =>
                  e.copy(pila = resto)
                case _ => e.copy(desbalance = true)
              }
            case _ => e
          }
      }

  def validarEstructuraAnidada(campo: String, valor: String): Either[String, Option[String]] =
    limpiarTexto(valor) match {
      case None => Right(None)
      case Some(txt) =>
        val fin = txt.foldLeft(EstadoLexico(Nil, None, escape = false, desbalance = false))(avanzar)
        if (!(txt.startsWith("[") || txt.startsWith("{")))
          Left(s"$campo: no inicia con [ o {")
        else if (fin.desbalance)
          Left(s"$campo: delimitadores desbalanceados")
        else if (fin.pila.nonEmpty || fin.comilla.isDefined)
          Left(s"$campo: estructura truncada (${fin.pila.size} delimitadores sin cerrar)")
        else Right(Some(txt))
    }

  // ---------------------------------------------------------------------------
  // R09. ratings: diccionario único {...} -> lista [{...}]; además valida truncamiento
  // ---------------------------------------------------------------------------
  def normalizarRatings(valor: String): Either[String, Option[String]] =
    validarEstructuraAnidada("ratings", valor)
      .map(_.map(txt => if (txt.startsWith("{")) s"[$txt]" else txt))

  // ---------------------------------------------------------------------------
  // R10. Duplicados por id: se conserva la versión más completa (empate: la primera)
  // Devuelve (únicos en orden de aparición, cantidad descartada).
  // ---------------------------------------------------------------------------
  def deduplicarPorId[A](registros: List[A])(idDe: A => Int)(
      completitud: A => Int
  ): (List[A], Int) = {
    val grupos  = registros.groupBy(idDe)
    val ordenId = registros.map(idDe).distinct
    val unicos  = ordenId.map(id => grupos(id).maxBy(completitud))
    (unicos, registros.size - unicos.size)
  }
}
