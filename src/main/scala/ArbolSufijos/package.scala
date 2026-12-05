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
  
  /*Función que devuelve si una secuencia de caracteres pertenece al árbol*/
  @tailrec
  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    t match {
      case Nodo(_, marcada, hijos) => //Separa el Nodo en sus elementos
        if (s.isEmpty) marcada //Si la secuencia esta vacía devuelve la marcada
        else hijos.find(h => raiz(h) == s.head) match { //En caso contrario intenta encontrar si el primer elemento de la secuencia está entre los hijos
          case Some(hijo) => pertenece(s.tail, hijo) //Si lo encuentra se llama recursivamente pasando lo que queda de la secuencia y el hijo(rama)
          case None => false //Si no lo encuentra devuelve false
        }
      case Hoja(_, marcada) => //Separa la Hoja en sus elementos
        if (s.isEmpty) marcada //Si la secuencia esta vacía devuelve la marcada
        else false //En caso contrario devuelve false
    }
  }
  /*Función que adiciona una Secuencia al Trie */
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

  /*Función que dada una secuencia de secuencias, obtiene todos los posibles sufijos de todas las secuencias,
  *devuelve el trie al cual pertenecen todos estos sufijos*/
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    val trieVacio: Trie = Nodo(' ', false, Nil)
    val listaSufijos = ss.flatMap(s => s.tails.toSeq.filter(_.nonEmpty)) //Obtiene todos los posibles sufijos de todas las secuencias
    listaSufijos.foldLeft(trieVacio)((t, s) => adicionar(s, t)) //Devuelve el trie al cual pertenecen todos estos sufijos
  }

}