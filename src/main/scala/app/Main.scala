package app

/** Punto de entrada: ejecuta las pruebas de las reglas y falla (código 1) si alguna no se cumple. */
object Main {
  def main(args: Array[String]): Unit = {
    val resultados = Pruebas.casos
    resultados.foreach { case (nombre, ok) => println(s"${if (ok) "OK   " else "FALLA"} $nombre") }

    val fallos = resultados.count { case (_, ok) => !ok }
    println(s"\n${resultados.size - fallos}/${resultados.size} pruebas correctas")
    if (fallos > 0) sys.exit(1)
  }
}
