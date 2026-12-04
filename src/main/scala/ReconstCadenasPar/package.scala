import common._
import scala.collection.parallel.CollectionConverters._
import Oraculo._
import ArbolSufijos._

package object ReconstCadenasPar {

  // Ahora versiones paralelas
  /*
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n), y un oráculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa paralelismo de tareas
  ...
  }
  */

  // Igual que reconstruirCadenaMejorado, pero el filtro con el oráculo
  // va en paralelo (.par) si sc tiene más de "umbral" cadenas.
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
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
  // va en paralelo (.par) si sc tiene más de "umbral" cadenas. n potencia de 2.
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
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

  /*
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oráculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 también son subsecuencias de s
    // Usa paralelismo de tareas y/o datos
  ...
  }
  */

  /*
  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    // recibe la longitud de la secuencia que hay que reconstruir (n, potencia de 2), y un oráculo para esa secuencia
    // y devuelve la secuencia reconstruida
    // Usa la propiedad de que si s=s1++s2 entonces s1 y s2 también son subsecuencias de s
    // Usa árboles de sufijos para guardar Seq[Seq[Char]]
    // Usa paralelismo de tareas y/o datos
  ...
  }
  */
}