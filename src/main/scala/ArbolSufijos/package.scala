import scala.annotation.tailrec

package object ArbolSufijos {
  // Definiendo otra estructura para manipular Seq[Seq[Char]]
  abstract class Trie
  case class Nodo(car: Char, marcada: Boolean, hijos: List[Trie]) extends Trie
  case class Hoja(car: Char, marcada: Boolean) extends Trie
  /*Función que devuelve el char del hijo donde este parado,
   independientemente si el hijo es un nodo o una hoja*/
  def raiz(t: Trie): Char = {
    t match {
    case Nodo(c,_,_) => c
    case Hoja(c,_ ) => c
    }
  }
  /*Función que devuelve los hijos del nodo donde este parado 
  o que devuelve un carácter si es una hoja donde se encuentra*/
  def cabezas(t: Trie): Seq[Char] = {
    t match {
    case Nodo(_,_,lt) => lt.map(t => raiz(t) )
    case Hoja (c,_) => Seq[Char] (c)
    }
  }
  /*Función que devuelve si una secuencia de caracteres pertenece al árbol,
  *toma el árbol e identifica si se encuentra sobre un nodo o una hoja
  * - Si es un Nodo lo descompone en sus componentes (_, marcada, hijos) y pregunta si la secuencia
  *   de caracteres está vacía, si es asi devuelve la marcada, en caso contrario, entre los hijos del
  *   nodo verifica si se encuentra el primer carácter de la secuencia, si el primer carácter si
  *   se encuentra entre los hijos del nodo, llama recursivamente a pertenece() pasándole como parámetro
  *   la secuencia si la cabeza y el hijo donde se encontraba(Trie), en caso de que no se hubiera encontrado
  *   el primer carácter de la secuencia devuelve false
  *
  * - Si se trata de una Hoja pregunta si la secuencia esta vacía, si es asi devuelve lo que tenga la
  *   marcada, en caso contrario devuelve false*/
  @tailrec
  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    t match {
      case Nodo(_, marcada, hijos) =>
        if (s.isEmpty) marcada
        else hijos.find(h => raiz(h) == s.head) match {
          case Some(hijo) => pertenece(s.tail, hijo)
          case None => false
        }
      case Hoja(_, marcada) =>
        if (s.isEmpty) marcada
        else false
    }
  }

  def adicionar(s: Seq[Char], t: Trie): Trie = {
    t match {
      case Nodo(car, marcada, hijos) => //Separa el Nodo en sus elementos
        s match {
          case Seq() => Nodo(car, true, hijos) //La secuencia está vacía y devuelve el Nodo con la marcada como True
          case sc+:s =>
            if(hijos.exists(h => raiz(h) == sc)) //¿Entre los hijos de Nodo está el primer elemento de la secuencia?.
              Nodo(car, marcada, hijos.map(h => if (raiz(h) == sc) adicionar(s, h) else h)) //Altera el hijo que contenía el primer elemento de la secuencia y no toca a los otros hijos
            else {
              Nodo(car, marcada, adicionar(s, Hoja(sc, false)) :: hijos) // Crea el hijo como Hoja con el carácter del primer elemento de la secuencia y lo junta con los otros hijos
            }
        }
      case Hoja(car, marcada) => //Separa la Hoja en sus elementos
        s match {
          case Seq() => Hoja(car,true) //La secuencia está vacía y devuelve la Hoja con la marcada como True
          case sc+:s => Nodo(car, marcada, List(adicionar(s, Hoja(sc, false))))// Crea el hijo como Hoja con el carácter del primer elemento de la secuencia
        }
    }
  }
  
  /*
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    
  }
   */
}