import ArbolSufijos._
import Oraculo._

package object ReconstCadenas {
  /*
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oráculo para esa secuencia
    // y devuelve la secuencia reconstruida
  ...
  }
 */

  // Reconstruye la cadena alargando de a una letra; en cada ronda
  // pega una letra a las cadenas válidas y deja solo las que el oráculo acepta.
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {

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
  // (pega parejas de cadenas válidas y filtra con el oráculo). n potencia de 2.
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {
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

  /*
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oráculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 también son subsecuencias de s
    // Usa el filtro para ir más rápido
  ...
  }
  */

  /*
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oráculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 también son subsecuencias de s
    // Usa el filtro para ir más rápido
    // Usa árboles de sufijos para guardar Seq[Seq[Char]]
  ...
  }
  */
}
