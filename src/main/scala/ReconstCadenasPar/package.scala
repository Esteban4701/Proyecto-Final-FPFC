import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._
import ReconstCadenas.reconstruirCadenaIngenuo
import scala.annotation.tailrec

package object ReconstCadenasPar {

  // Ahora versiones paralelas
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val totalCandidatas = math.pow(alfabeto.length, n)
    if (n <= 1 || totalCandidatas <= umbral) reconstruirCadenaIngenuo(n, o)
    else {
      // Cada tarea explora las cadenas que empiezan con las letras de su mitad.
      @tailrec
      def buscar(primerasLetras: Seq[Char]): Seq[Char] = primerasLetras match {
        case Seq() => Seq()
        case letra +: resto =>
          val sufijo = reconstruirCadenaIngenuo(n - 1, s => o(letra +: s))
          if (sufijo.nonEmpty) letra +: sufijo
          else buscar(resto)
      }

      val (izquierda, derecha) = alfabeto.splitAt(alfabeto.length / 2)
      val (resultadoIzq, resultadoDer) = parallel(buscar(izquierda), buscar(derecha))
      if (resultadoIzq.nonEmpty) resultadoIzq else resultadoDer
    }
  }

  // Igual que reconstruirCadenaMejorado, pero el filtro con el oráculo
  // va en paralelo (.par) si sc tiene más de "umbral" cadenas.
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def aux(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k == n) sc.head
      else {
        val candidatas = for {
          cadena <- sc
          letra <- alfabeto
        } yield cadena :+ letra
        val validas =
          if (sc.size > umbral) candidatas.par.filter(o).toList
          else candidatas.filter(o)
        aux(k + 1, validas)
      }
    }

    aux(0, Seq(Seq()))
  }

  // Igual que reconstruirCadenaTurbo, pero el filtro con el oráculo
  // va en paralelo (.par) si sc tiene más de "umbral" cadenas. n potencia de 2 y n ≥ 2.
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def aux(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k == n) sc.head
      else {
        val candidatas = for {
          c1 <- sc
          c2 <- sc
        } yield c1 ++ c2
        val validas =
          if (sc.size > umbral) candidatas.par.filter(o).toList
          else candidatas.filter(o)
        aux(k+k , validas)
      }
    }

    aux(1, alfabeto.map(letra => Seq(letra)))
  }

  // Filtrar paralelo: es el filtrar de la version secuencial (mismo for), paralelizado con
  // tareas. Igual que en la secuencial, la pregunta "esta w en SC" la recibo por parametro
  // (estaEnSC), asi lo comparten Turbo mejorada y Turbo acelerada.
  def filtrarPar(umbral: Int)(sc: Seq[Seq[Char]], k: Int, estaEnSC: Seq[Char] => Boolean): Seq[Seq[Char]] = {

    // Este es el mismo for del secuencial, solo que recibe por parametro la parte de SC
    // que recorre s1 (s2 sigue recorriendo todo SC)
    def combinar(primeros: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      for {
        s1 <- primeros
        s2 <- sc
        s = s1 ++ s2
        if s.sliding(k).forall(w => estaEnSC(w))
      } yield s
    }

    // Si el pedazo es grande lo parto a la mitad y trabajo las dos mitades en paralelo;
    // si es pequeno (<= umbral) lo hago secuencial. Uno izq ++ der para que el resultado
    // quede en el mismo orden que el del secuencial.
    def dividir(primeros: Seq[Seq[Char]]): Seq[Seq[Char]] = {
      if (primeros.length <= umbral || primeros.length < 2) combinar(primeros)
      else {
        val (izq, der) = primeros.splitAt(primeros.length / 2)
        val (r1, r2) = parallel(dividir(izq), dividir(der))
        r1 ++ r2
      }
    }

    dividir(sc)
  }

  // Reconstruccion turbo con filtro (paralela): es el ciclo secuencial que comparten Turbo
  // mejorada y Turbo acelerada, con dos cambios controlados por el umbral (que miro contra
  // el tamano del conjunto con el que se trabaja):
  //  1. Filtrar: paralelismo de tareas (filtrarPar).
  //  2. Consultas al oraculo: paralelismo de datos con .par, porque cada consulta es
  //     independiente de las demas y es lo que mas se demora.
  // Igual que en la secuencial, como se pregunta si w esta en SC lo recibo por parametro
  // (preguntaSC) y asi lo escribo una sola vez.
  def reconstruirTurboConFiltroPar(umbral: Int)(n: Int, o: Oraculo,
                                                preguntaSC: Seq[Seq[Char]] => (Seq[Char] => Boolean)): Seq[Char] = {

    @tailrec
    def iterar(sc: Seq[Seq[Char]], k: Int): Seq[Char] = {
      if (k >= n) sc.head
      else {
        val candidatas = filtrarPar(umbral)(sc, k, preguntaSC(sc))
        // Si hay muchas candidatas las consulto en paralelo (.par), si no, secuencial
        val siguiente =
          if (candidatas.length > umbral) candidatas.par.filter(w => o(w)).toList
          else candidatas.filter(w => o(w))
        iterar(siguiente, 2 * k)
      }
    }

    iterar(alfabeto.map(c => Seq(c)).filter(w => o(w)), 1)
  }

  // ---------------------------------------------------------------------------
  // Turbo mejorada (paralela)
  // ---------------------------------------------------------------------------

  // Es la secuencial paralelizada: SC se ve como secuencia, preguntar si w esta es contains.
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    reconstruirTurboConFiltroPar(umbral)(n, o, sc => (w: Seq[Char]) => sc.contains(w))
  }

  // ---------------------------------------------------------------------------
  // Turbo acelerada (paralela)
  // ---------------------------------------------------------------------------

  // Es la secuencial de Turbo acelerada paralelizada. El arbol de sufijos es inmutable,
  // entonces las tareas lo pueden leer al mismo tiempo sin problema. El arbol se sigue
  // construyendo secuencial (una vez por vuelta).
  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    reconstruirTurboConFiltroPar(umbral)(n, o, sc => {
      val t = arbolDeSufijos(sc)
      (w: Seq[Char]) => pertenece(w, t)
    })
  }

}
