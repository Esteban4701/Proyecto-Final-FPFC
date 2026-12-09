import ArbolSufijos._
import Oraculo._
import scala.annotation.tailrec

package object ReconstCadenas {
  // Recorre las candidatas en el orden del alfabeto y consulta el oráculo
  // únicamente cuando la cadena tiene longitud n.
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def buscar(pendientes: List[Seq[Char]]): Seq[Char] = pendientes match {
      case Nil => Seq()
      case candidata :: resto =>
        if (candidata.length < n) {
          val extensiones = alfabeto.map(letra => candidata :+ letra).toList
          buscar(extensiones ++ resto)
        } else if (o(candidata)) candidata
        else buscar(resto)
    }

    if (n < 0) Seq()
    else buscar(List(Seq()))
  }

  // Reconstruye la cadena alargando de a una letra; en cada ronda
  // pega una letra a las cadenas válidas y deja solo las que el oráculo acepta.
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def aux(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k == n ) sc.head
      else {
        val candidatas = for {
          cadena <- sc
          letra <- alfabeto
        } yield cadena :+ letra
        val validas = candidatas.filter(o)
        aux(k + 1, validas)
      }
    }

    aux(0 , Seq(Seq()))
  }

  // Reconstruye la cadena duplicando la longitud en cada ronda
  // (pega parejas de cadenas válidas y filtra con el oráculo). n potencia de 2 y n ≥ 2.
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def aux(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k == n) sc.head
      else {
        val candidatas = for {
          c1 <- sc
          c2 <- sc
        } yield c1 ++ c2
        val validas = candidatas.filter(o)
        aux(k+k , validas)
      }
    }

    aux(1, alfabeto.map(letra => Seq(letra)))
  }


  // Filtrar(SC, k): de todas las concatenaciones s1 ++ s2 con s1, s2 en SC, me quedo solo
  // con las s que tienen TODAS sus subcadenas de longitud k dentro de SC. Si alguna no esta
  // en SC, esa s no puede ser subcadena de la cadena buscada y no vale la pena preguntarle
  // al oraculo.
  // Como Turbo mejorada y Turbo acelerada filtran igual y solo cambia como se pregunta si
  // una ventana w esta en SC (en una secuencia o en el arbol de sufijos), esa pregunta la
  // recibo por parametro (estaEnSC) y asi escribo filtrar una sola vez.
  def filtrar(sc: Seq[Seq[Char]], k: Int, estaEnSC: Seq[Char] => Boolean): Seq[Seq[Char]] = {
    for {
      s1 <- sc
      s2 <- sc
      s = s1 ++ s2
      if s.sliding(k).forall(w => estaEnSC(w))
    } yield s
  }

  // Reconstruccion turbo con filtro: es el ciclo que comparten Turbo mejorada y Turbo
  // acelerada, asi que lo escribo una sola vez. Lo unico que cambia entre las dos es como se
  // pregunta si una ventana esta en SC, y eso lo recibo por parametro: preguntaSC recibe SC y
  // devuelve la pregunta "esta w en SC?" ya armada para ese SC (en la acelerada, ahi es donde
  // se construye el arbol de sufijos, una sola vez por vuelta).
  def reconstruirTurboConFiltro(n: Int, o: Oraculo,
                                preguntaSC: Seq[Seq[Char]] => (Seq[Char] => Boolean)): Seq[Char] = {

    // El while del pseudocodigo lo escribo como recursion de cola: sc son las cadenas de
    // longitud k que ya confirmo el oraculo. Cuando k llega a n, sc tiene una sola cadena
    // (de longitud n y subcadena de S, o sea S misma) y esa es la respuesta.
    @tailrec
    def iterar(sc: Seq[Seq[Char]], k: Int): Seq[Char] = {
      if (k >= n) sc.head
      else {
        val candidatas = filtrar(sc, k, preguntaSC(sc)) // candidatas de longitud 2k
        val siguiente = candidatas.filter(w => o(w)) // solo estas se consultan al oraculo
        iterar(siguiente, 2 * k)
      }
    }

    // SC1: las letras del alfabeto que el oraculo confirma (una letra que no esta en S
    // nunca puede aparecer en una subcadena de S, asi me ahorro candidatas desde el inicio)
    iterar(alfabeto.map(c => Seq(c)).filter(w => o(w)), 1)
  }

  // ---------------------------------------------------------------------------
  // Turbo mejorada (secuencial)
  // ---------------------------------------------------------------------------

  // Recibe n (potencia de 2) y el oraculo, y devuelve la cadena que representa el oraculo.
  // Aqui SC se ve como secuencia, entonces preguntar si w esta en SC es contains (lineal).
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    reconstruirTurboConFiltro(n, o, sc => (w: Seq[Char]) => sc.contains(w))
  }

  // ---------------------------------------------------------------------------
  // Turbo acelerada (secuencial)
  // ---------------------------------------------------------------------------

  // Es lo mismo que Turbo mejorada, pero SC se guarda en un arbol de sufijos para que
  // preguntar si una cadena esta en SC ya no recorra toda la secuencia. Como todas las
  // cadenas de SC miden k y las ventanas w tambien, w pertenece al arbol exactamente cuando
  // w esta en SC.
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {
    reconstruirTurboConFiltro(n, o, sc => {
      val t = arbolDeSufijos(sc) // el arbol de SC se construye una sola vez por vuelta
      (w: Seq[Char]) => pertenece(w, t)
    })
  }

}
