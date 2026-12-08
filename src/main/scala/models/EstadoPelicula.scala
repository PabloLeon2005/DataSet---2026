package models

/** Catálogo cerrado de valores válidos de `status`. */
sealed trait EstadoPelicula {
  def etiqueta: String
}

object EstadoPelicula {
  case object Released       extends EstadoPelicula { val etiqueta = "Released" }
  case object Rumored        extends EstadoPelicula { val etiqueta = "Rumored" }
  case object PostProduction extends EstadoPelicula { val etiqueta = "Post Production" }
  case object InProduction   extends EstadoPelicula { val etiqueta = "In Production" }
  case object Planned        extends EstadoPelicula { val etiqueta = "Planned" }
  case object Canceled       extends EstadoPelicula { val etiqueta = "Canceled" }

  val todos: List[EstadoPelicula] =
    List(Released, Rumored, PostProduction, InProduction, Planned, Canceled)
}
