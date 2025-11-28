case class Estudiante(nombre: String, notas: List[Double])

val estudiantes: List[Estudiante] = List(
  Estudiante("Ana",       List(8.5, 9.0, 9.2, 8.8, 9.1)),
  Estudiante("Juan",      List(7.5, 8.0, 7.8, 7.9, 8.1)),
  Estudiante("María",     List(9.5, 9.0, 8.9, 9.1, 9.2)),
  Estudiante("Carlos",    List(6.0, 7.0, 8.5, 5.5, 7.8)),
  Estudiante("Lucía",     List(9.0, 8.8, 9.2, 9.1, 8.9)),
  Estudiante("Pedro",     List(5.0, 6.0, 7.5, 7.8, 8.0)),
  Estudiante("Sofía",     List(8.8, 8.7, 8.9, 8.6, 8.8)),
  Estudiante("Diego",     List(7.2, 7.5, 7.8, 7.9, 7.0)),
  Estudiante("Elena",     List(9.1, 9.0, 9.3, 9.2, 9.4)),
  Estudiante("Raúl",      List(6.5, 6.8, 7.0, 7.2, 7.1)),
  Estudiante("Patricia",  List(8.0, 7.8, 8.2, 8.1, 8.0)),
  Estudiante("Fernando",  List(9.5, 8.5, 9.0, 8.8, 7.5)),
  Estudiante("Mónica",    List(8.2, 8.3, 8.1, 8.4, 8.3)),
  Estudiante("Héctor",    List(7.0, 7.2, 7.1, 7.3, 7.2)),
  Estudiante("Gabriela",  List(9.0, 9.1, 9.2, 9.0, 9.1)),
  Estudiante("Andrés",    List(6.8, 7.0, 6.9, 7.1, 7.0)),
  Estudiante("Valeria",   List(8.9, 9.0, 8.8, 8.9, 9.1)),
  Estudiante("Jorge",     List(7.5, 7.6, 7.4, 7.7, 7.6)),
  Estudiante("Carmen",    List(9.3, 9.2, 9.4, 9.5, 9.3)),
  Estudiante("Luis",      List(5.5, 6.0, 6.5, 6.8, 7.0)),
  Estudiante("Natalia",   List(8.0, 8.1, 8.2, 8.0, 8.1)),
  Estudiante("Sebastián", List(7.8, 8.0, 8.2, 7.9, 8.1))
)

def calcularConsistenciaEstudiantes(estudiantes: List[Estudiante]): String = {

  def calcularMaxMin(notas: List[Double]): (Double, Double) = {
    def recorrer(ns: List[Double], max: Double, min: Double): (Double, Double) = {
      if (ns.isEmpty) (max, min)
      else {
        val nuevoMax = if (ns(0) > max) ns(0) else max
        val nuevoMin = if (ns(0) < min) ns(0) else min
        recorrer(ns.tail, nuevoMax, nuevoMin)
      }
    }
    recorrer(notas.tail, notas(0), notas(0))
  }

  val notasMayTres: List[Estudiante] =
    estudiantes.filter(j => j.notas.size >= 3)

  if (notasMayTres.isEmpty) {
    "No se encontraron valores, Error"
  } else {

    def encontrarMejor(estudiantes: List[Estudiante], mejorNombre: String, mejorConsistencia: Double): (String, Double) = {
      if (estudiantes.isEmpty) (mejorNombre, mejorConsistencia)
      else {
        val estudiante = estudiantes(0)
        val (max, min) = calcularMaxMin(estudiante.notas)
        val consistencia = max - min

        if (consistencia < mejorConsistencia)
          encontrarMejor(estudiantes.tail, estudiante.nombre, consistencia)
        else
          encontrarMejor(estudiantes.tail, mejorNombre, mejorConsistencia)
      }
    }

    val primero = notasMayTres(0)
    val (maxPrimero, minPrimero) = calcularMaxMin(primero.notas)
    val (nombreMejor, menorConsistencia) = encontrarMejor(notasMayTres.tail, primero.nombre, maxPrimero - minPrimero)

    s"Estudiante: $nombreMejor, Consistencia: $menorConsistencia"
  }
}