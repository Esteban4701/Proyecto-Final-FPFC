import org.scalameter._
import scala.util.Random
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import java.util.concurrent.atomic.AtomicInteger

val random = new Random()

def secAlAzar(long:Int, s:Seq[Char]): Seq[Char] = {
  //Crea una secuencia de long caracteres del alfabeto,
  // escogidos de forma aleatoria, terminando en s
  if (s.length==long) s
  else {
    val indiceAzar=random.nextInt(4)
    secAlAzar(long,alfabeto(indiceAzar)+:s)
  }
}

def medir[T](bloque: => T) =
  config(
    Key.exec.minWarmupRuns := 2,
    Key.exec.maxWarmupRuns := 3,
    Key.exec.benchRuns := 3,
    Key.verbose := false
  ) withWarmer(new Warmer.Default) measure bloque

val resultadosIngenuo = for {
  s <- Seq[Seq[Char]](Seq(), Seq('c'), Seq('g', 'a', 'c'), List.fill(4)('t'))
  o = crearOraculo(0)(s)
} yield (
  reconstruirCadenaIngenuo(s.length, o) == s,
  reconstruirCadenaIngenuoPar(1)(s.length, o) == s,
  reconstruirCadenaIngenuoPar(256)(s.length, o) == s
)
resultadosIngenuo.forall { case (secuencial, paralela, conUmbralAlto) =>
  secuencial && paralela && conUmbralAlto
}

// Columnas: longitud, umbral, tiempo secuencial, tiempo paralelo y aceleración.
// Se mide el peor caso con la última candidata y un oráculo de 1 ms.
// Para estas longitudes, el umbral 1 activa las tareas y el 256 usa la búsqueda secuencial.
val tablaIngenuo = for {
  n <- Seq(2, 3, 4)
  s = List.fill(n)('t')
  o = crearOraculo(1)(s)
  tSec = medir { reconstruirCadenaIngenuo(n, o) }
  umbral <- Seq(1, 256)
  tPar = medir { reconstruirCadenaIngenuoPar(umbral)(n, o) }
} yield (n, umbral, tSec.value, tPar.value, tSec.value / tPar.value)

val tabla = for {
  n <- Seq(8, 16, 32)
  s = secAlAzar(n, Seq())
  o = crearOraculo(1)(s)
  tSec = medir { reconstruirCadenaMejorado(n, o) }
  tPar = medir { reconstruirCadenaMejoradoPar(2)(n, o) }
} yield (n, tSec.value, tPar.value, tSec.value / tPar.value)

/*
val costoOraculo = 1

val sec1=Seq('a', 'c', 'c', 'a')
val sec2 = Seq('a', 'c', 'g', 'c', 'a')
val sec3=secAlAzar(10,Seq())

val or_1=crearOraculo(costoOraculo)(sec1)
val or_2=crearOraculo(costoOraculo)(sec2)
val or_3=crearOraculo(costoOraculo)(sec3)

reconstruirCadenaIngenuo(sec1.length, or_1)
reconstruirCadenaIngenuo(sec2.length, or_2)
reconstruirCadenaIngenuo(sec3.length, or_3)

def secsCortasParaPruebas(n:Int):Seq[Seq[Char]] = for {
  i <- 1 to n
  s = secAlAzar(i,Seq())
} yield s

def secsLargasParaPruebas(n:Int):Seq[Seq[Char]] = for {
  i <- 1 to n
  s = secAlAzar(math.pow(2,i).toInt,Seq())
} yield s

def pruebasIngenuo (ss:Seq[Seq[Char]]) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
} yield (s,reconstruirCadenaIngenuo(s.length,o))



def pruebasMejorado (ss:Seq[Seq[Char]]) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
} yield (s.length, s,reconstruirCadenaMejorado(s.length,o))



def pruebasTurbo (ss:Seq[Seq[Char]]) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
} yield (s.length, s,reconstruirCadenaTurbo(s.length,o))

def pruebasTurboMejorada (ss:Seq[Seq[Char]]) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
} yield (s.length, s,reconstruirCadenaTurboMejorada(s.length,o))



def pruebasTurboAcelerada(ss:Seq[Seq[Char]]) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
} yield (s.length, s,reconstruirCadenaTurboAcelerada(s.length,o))


// Secuencias para pruebas
val ss1_10=secsCortasParaPruebas(10)
val ss1_16=secsCortasParaPruebas(16)
val ss2_1024 = secsLargasParaPruebas(10)
val ss2_2048 = secsLargasParaPruebas(11)
val ss2_4096 = secsLargasParaPruebas(12)
val s1_8 = ss1_10(7)
val s2_8 = ss1_16(7)
val s1_10 = ss1_10.reverse(0)
val s1_11=ss1_16(10)
val s1_12 = ss1_16(11)
val s1_13 = ss1_16(12)
val s1_14 = ss1_16(13)
val s1_15 = ss1_16(14)
val s1_16 = ss1_16(15)
val s1_32 = ss2_1024(4)
val s2_32 = ss2_2048(4)
val s3_32 = ss2_4096(4)
val s1_64 = ss2_1024(5)
val s2_64 = ss2_2048(5)
val s3_64 = ss2_4096(5)
val s1_128 = ss2_1024(6)
val s2_128 = ss2_2048(6)
val s3_128 = ss2_4096(6)
val s1_256 = ss2_1024(7)
val s2_256 = ss2_2048(7)
val s3_256 = ss2_4096(7)
val s1_512 = ss2_1024(8)
val s2_512 = ss2_2048(8)
val s3_512 = ss2_4096(8)
val s1_1024 = ss2_1024(9)
val s2_1024 = ss2_2048(9)
val s3_1024 = ss2_4096(9)
val s1_2048 = ss2_2048(10)
val s2_2048 = ss2_4096(10)
val s1_4096 = ss2_4096(11)


// Pruebas funcionales

// secuencias de longitud 8
reconstruirCadenaIngenuo(s1_8.length, crearOraculo(costoOraculo)(s1_8))
reconstruirCadenaIngenuo(s2_8.length, crearOraculo(costoOraculo)(s2_8))
reconstruirCadenaMejorado(s1_8.length, crearOraculo(costoOraculo)(s1_8))
reconstruirCadenaMejorado(s2_8.length, crearOraculo(costoOraculo)(s2_8))
reconstruirCadenaTurbo(s1_8.length, crearOraculo(costoOraculo)(s1_8))
reconstruirCadenaTurbo(s2_8.length, crearOraculo(costoOraculo)(s2_8))
reconstruirCadenaTurboMejorada(s1_8.length, crearOraculo(costoOraculo)(s1_8))
reconstruirCadenaTurboMejorada(s2_8.length, crearOraculo(costoOraculo)(s2_8))
reconstruirCadenaTurboAcelerada(s1_8.length, crearOraculo(costoOraculo)(s1_8))
reconstruirCadenaTurboAcelerada(s2_8.length, crearOraculo(costoOraculo)(s2_8))
// secuencias de longitud 16
reconstruirCadenaMejorado(s1_16.length, crearOraculo(costoOraculo)(s1_16))
reconstruirCadenaTurbo(s1_16.length, crearOraculo(costoOraculo)(s1_16))
reconstruirCadenaTurboMejorada(s1_16.length, crearOraculo(costoOraculo)(s1_16))
reconstruirCadenaTurboAcelerada(s1_16.length, crearOraculo(costoOraculo)(s1_16))

// secuencias de longitud 32
reconstruirCadenaMejorado(s1_32.length, crearOraculo(costoOraculo)(s1_32))
reconstruirCadenaMejorado(s2_32.length, crearOraculo(costoOraculo)(s2_32))
reconstruirCadenaMejorado(s3_32.length, crearOraculo(costoOraculo)(s3_32))
reconstruirCadenaTurbo(s1_32.length, crearOraculo(costoOraculo)(s1_32))
reconstruirCadenaTurbo(s2_32.length, crearOraculo(costoOraculo)(s2_32))
reconstruirCadenaTurbo(s3_32.length, crearOraculo(costoOraculo)(s3_32))
reconstruirCadenaTurboMejorada(s1_32.length, crearOraculo(costoOraculo)(s1_32))
reconstruirCadenaTurboMejorada(s2_32.length, crearOraculo(costoOraculo)(s2_32))
reconstruirCadenaTurboMejorada(s3_32.length, crearOraculo(costoOraculo)(s3_32))
reconstruirCadenaTurboAcelerada(s1_32.length, crearOraculo(costoOraculo)(s1_32))
reconstruirCadenaTurboAcelerada(s2_32.length, crearOraculo(costoOraculo)(s2_32))
reconstruirCadenaTurboAcelerada(s3_32.length, crearOraculo(costoOraculo)(s3_32))


// secuencias de longitud 64
reconstruirCadenaMejorado(s1_64.length, crearOraculo(costoOraculo)(s1_64))
reconstruirCadenaMejorado(s2_64.length, crearOraculo(costoOraculo)(s2_64))
reconstruirCadenaMejorado(s3_64.length, crearOraculo(costoOraculo)(s3_64))
reconstruirCadenaTurbo(s1_64.length, crearOraculo(costoOraculo)(s1_64))
reconstruirCadenaTurbo(s2_64.length, crearOraculo(costoOraculo)(s2_64))
reconstruirCadenaTurbo(s3_64.length, crearOraculo(costoOraculo)(s3_64))
reconstruirCadenaTurboMejorada(s1_64.length, crearOraculo(costoOraculo)(s1_64))
reconstruirCadenaTurboMejorada(s2_64.length, crearOraculo(costoOraculo)(s2_64))
reconstruirCadenaTurboMejorada(s3_64.length, crearOraculo(costoOraculo)(s3_64))
reconstruirCadenaTurboAcelerada(s1_64.length, crearOraculo(costoOraculo)(s1_64))
reconstruirCadenaTurboAcelerada(s2_64.length, crearOraculo(costoOraculo)(s2_64))
reconstruirCadenaTurboAcelerada(s3_64.length, crearOraculo(costoOraculo)(s3_64))

// secuencias de longitud 128
reconstruirCadenaMejorado(s1_128.length, crearOraculo(costoOraculo)(s1_128))
reconstruirCadenaMejorado(s2_128.length, crearOraculo(costoOraculo)(s2_128))
reconstruirCadenaMejorado(s3_128.length, crearOraculo(costoOraculo)(s3_128))
reconstruirCadenaTurbo(s1_128.length, crearOraculo(costoOraculo)(s1_128))
reconstruirCadenaTurbo(s2_128.length, crearOraculo(costoOraculo)(s2_128))
reconstruirCadenaTurbo(s3_128.length, crearOraculo(costoOraculo)(s3_128))
reconstruirCadenaTurboMejorada(s1_128.length, crearOraculo(costoOraculo)(s1_128))
reconstruirCadenaTurboMejorada(s2_128.length, crearOraculo(costoOraculo)(s2_128))
reconstruirCadenaTurboMejorada(s3_128.length, crearOraculo(costoOraculo)(s3_128))
reconstruirCadenaTurboAcelerada(s1_128.length, crearOraculo(costoOraculo)(s1_128))
reconstruirCadenaTurboAcelerada(s2_128.length, crearOraculo(costoOraculo)(s2_128))
reconstruirCadenaTurboAcelerada(s3_128.length, crearOraculo(costoOraculo)(s3_128))

// secuencias de longitud 256
reconstruirCadenaMejorado(s1_256.length, crearOraculo(costoOraculo)(s1_256))
reconstruirCadenaMejorado(s2_256.length, crearOraculo(costoOraculo)(s2_256))
reconstruirCadenaMejorado(s3_256.length, crearOraculo(costoOraculo)(s3_256))
reconstruirCadenaTurbo(s1_256.length, crearOraculo(costoOraculo)(s1_256))
reconstruirCadenaTurbo(s2_256.length, crearOraculo(costoOraculo)(s2_256))
reconstruirCadenaTurbo(s3_256.length, crearOraculo(costoOraculo)(s3_256))
reconstruirCadenaTurboMejorada(s1_256.length, crearOraculo(costoOraculo)(s1_256))
reconstruirCadenaTurboMejorada(s2_256.length, crearOraculo(costoOraculo)(s2_256))
reconstruirCadenaTurboMejorada(s3_256.length, crearOraculo(costoOraculo)(s3_256))
reconstruirCadenaTurboAcelerada(s1_256.length, crearOraculo(costoOraculo)(s1_256))
reconstruirCadenaTurboAcelerada(s2_256.length, crearOraculo(costoOraculo)(s2_256))
reconstruirCadenaTurboAcelerada(s3_256.length, crearOraculo(costoOraculo)(s3_256))

// secuencias de longitud 512
reconstruirCadenaMejorado(s1_512.length, crearOraculo(costoOraculo)(s1_512))
reconstruirCadenaMejorado(s2_512.length, crearOraculo(costoOraculo)(s2_512))
reconstruirCadenaMejorado(s3_512.length, crearOraculo(costoOraculo)(s3_512))
reconstruirCadenaTurbo(s1_512.length, crearOraculo(costoOraculo)(s1_512))
reconstruirCadenaTurbo(s2_512.length, crearOraculo(costoOraculo)(s2_512))
reconstruirCadenaTurbo(s3_512.length, crearOraculo(costoOraculo)(s3_512))
reconstruirCadenaTurboMejorada(s1_512.length, crearOraculo(costoOraculo)(s1_512))
reconstruirCadenaTurboMejorada(s2_512.length, crearOraculo(costoOraculo)(s2_512))
reconstruirCadenaTurboMejorada(s3_512.length, crearOraculo(costoOraculo)(s3_512))
reconstruirCadenaTurboAcelerada(s1_512.length, crearOraculo(costoOraculo)(s1_512))
reconstruirCadenaTurboAcelerada(s2_512.length, crearOraculo(costoOraculo)(s2_512))
reconstruirCadenaTurboAcelerada(s3_512.length, crearOraculo(costoOraculo)(s3_512))


// secuencias de longitud 1024
reconstruirCadenaMejorado(s1_1024.length, crearOraculo(costoOraculo)(s1_1024))
reconstruirCadenaMejorado(s2_1024.length, crearOraculo(costoOraculo)(s2_1024))
reconstruirCadenaMejorado(s3_1024.length, crearOraculo(costoOraculo)(s3_1024))
reconstruirCadenaTurbo(s1_1024.length, crearOraculo(costoOraculo)(s1_1024))
reconstruirCadenaTurbo(s2_1024.length, crearOraculo(costoOraculo)(s2_1024))
reconstruirCadenaTurbo(s3_1024.length, crearOraculo(costoOraculo)(s3_1024))
reconstruirCadenaTurboMejorada(s1_1024.length, crearOraculo(costoOraculo)(s1_1024))
reconstruirCadenaTurboMejorada(s2_1024.length, crearOraculo(costoOraculo)(s2_1024))
reconstruirCadenaTurboMejorada(s3_1024.length, crearOraculo(costoOraculo)(s3_1024))
reconstruirCadenaTurboAcelerada(s1_1024.length, crearOraculo(costoOraculo)(s1_1024))
reconstruirCadenaTurboAcelerada(s2_1024.length, crearOraculo(costoOraculo)(s2_1024))
reconstruirCadenaTurboAcelerada(s3_1024.length, crearOraculo(costoOraculo)(s3_1024))

// Pruebas por lotes

pruebasIngenuo(ss1_10)
pruebasIngenuo(ss1_16.slice(0,10))
pruebasIngenuo(ss1_16.slice(0,11))
pruebasIngenuo(ss1_16.slice(0,12))
pruebasIngenuo(ss1_16.slice(0,13))
pruebasIngenuo(ss1_16.slice(0,14))
pruebasIngenuo(ss1_16.slice(0,15))
pruebasIngenuo(ss1_16)

// con n=13 casi no puede, con n= 14, no pudo


pruebasMejorado(ss1_10)
pruebasMejorado(ss1_16.slice(0,10))
pruebasMejorado(ss1_16.slice(0,11))
pruebasMejorado(ss1_16.slice(0,12))
pruebasMejorado(ss1_16.slice(0,13))
pruebasMejorado(ss1_16.slice(0,14))
pruebasMejorado(ss1_16.slice(0,15))
pruebasMejorado(ss1_16)
pruebasMejorado(ss2_1024)
pruebasMejorado(ss2_2048)
pruebasMejorado(ss2_4096)
// con n=2^11  pudo, con n= 2^12, no pudo

pruebasTurbo(ss1_10)
pruebasTurbo(ss1_16.slice(0,10))
pruebasTurbo(ss1_16.slice(0,11))
pruebasTurbo(ss1_16.slice(0,12))
pruebasTurbo(ss1_16.slice(0,13))
pruebasTurbo(ss1_16.slice(0,14))
pruebasTurbo(ss1_16.slice(0,15))
pruebasTurbo(ss1_16)
pruebasTurbo(ss2_1024)
pruebasTurbo(ss2_2048)
pruebasTurbo(ss2_4096)

pruebasTurboMejorada(ss1_10)
pruebasTurboMejorada(ss1_16.slice(0,10))
pruebasTurboMejorada(ss1_16.slice(0,11))
pruebasTurboMejorada(ss1_16.slice(0,12))
pruebasTurboMejorada(ss1_16.slice(0,13))
pruebasTurboMejorada(ss1_16.slice(0,14))
pruebasTurboMejorada(ss1_16.slice(0,15))
pruebasTurboMejorada(ss1_16)
pruebasTurboMejorada(ss2_1024)
pruebasTurboMejorada(ss2_2048)
pruebasTurboMejorada(ss2_4096)

pruebasTurboAcelerada(ss1_10)
pruebasTurboAcelerada(ss1_16.slice(0,10))
pruebasTurboAcelerada(ss1_16.slice(0,11))
pruebasTurboAcelerada(ss1_16.slice(0,12))
pruebasTurboAcelerada(ss1_16.slice(0,13))
pruebasTurboAcelerada(ss1_16.slice(0,14))
pruebasTurboAcelerada(ss1_16.slice(0,15))
pruebasTurboAcelerada(ss1_16)
pruebasTurboAcelerada(ss2_1024)
pruebasTurboAcelerada(ss2_2048)
pruebasTurboAcelerada(ss2_4096)



*/


//WIZAOS PRUEBAS
// Pruebas de mis funciones: Turbo mejorada y Turbo acelerada (secuenciales y paralelas)

// Cadena aleatoria de longitud n sobre el alfabeto (semilla fija para repetir las pruebas)
val randomTurbo = new scala.util.Random(2026)
def secuenciaAleatoria(n: Int): Seq[Char] =
  Seq.fill(n)(alfabeto(randomTurbo.nextInt(alfabeto.length)))

// Envuelve un oraculo para contar cuantas consultas recibe
def oraculoContado(sec: Seq[Char]): (Oraculo, AtomicInteger) = {
  val contador = new AtomicInteger(0)
  val base = crearOraculo(0)(sec)
  ((s: Seq[Char]) => { contador.incrementAndGet(); base(s) }, contador)
}

// --- 1. Ejemplo del enunciado (longitud 8, potencia de 2) ---
val ejemplo = List('g', 'a', 'a', 't', 'c', 'c', 'a', 'g')
val oEjemplo = crearOraculo(1)(ejemplo)
reconstruirCadenaTurboMejorada(ejemplo.length, oEjemplo)
reconstruirCadenaTurboAcelerada(ejemplo.length, oEjemplo)
reconstruirCadenaTurboMejoradaPar(2)(ejemplo.length, oEjemplo)
reconstruirCadenaTurboAceleradaPar(2)(ejemplo.length, oEjemplo)

// --- 2. Casos borde ---
val unaLetra = List('c')
reconstruirCadenaTurboMejorada(1, crearOraculo(0)(unaLetra))   // List(c)
reconstruirCadenaTurboAcelerada(1, crearOraculo(0)(unaLetra))  // List(c)
val repetida = List.fill(16)('a')
reconstruirCadenaTurboMejorada(16, crearOraculo(0)(repetida))  // 16 letras 'a'
reconstruirCadenaTurboAcelerada(16, crearOraculo(0)(repetida)) // 16 letras 'a'

// --- 3. Pruebas aleatorias: cada fila es (n, mejorada, acelerada, mejoradaPar, aceleradaPar)
// y todas deben dar true, o sea, reconstruyen exactamente la cadena original
val resultados = for {
  n <- List(1, 2, 4, 8, 16, 32)
  _ <- 1 to 5
  sec = secuenciaAleatoria(n)
  o = crearOraculo(0)(sec)
} yield (
  n,
  reconstruirCadenaTurboMejorada(n, o) == sec,
  reconstruirCadenaTurboAcelerada(n, o) == sec,
  reconstruirCadenaTurboMejoradaPar(4)(n, o) == sec,
  reconstruirCadenaTurboAceleradaPar(4)(n, o) == sec
)
resultados.forall { case (_, a, b, c, d) => a && b && c && d } // debe dar true
resultados.filterNot { case (_, a, b, c, d) => a && b && c && d } // debe dar List()

// --- 4. Misma cantidad de consultas al oraculo ---
// Mejorada y acelerada filtran igual (solo cambia como se busca en SC) y la paralela no
// cambia que se pregunta, entonces las cuatro deben hacer exactamente las mismas consultas
val consultas = for {
  n <- List(4, 8, 16, 32)
  sec = secuenciaAleatoria(n)
} yield {
  val (o1, c1) = oraculoContado(sec); reconstruirCadenaTurboMejorada(n, o1)
  val (o2, c2) = oraculoContado(sec); reconstruirCadenaTurboAcelerada(n, o2)
  val (o3, c3) = oraculoContado(sec); reconstruirCadenaTurboMejoradaPar(4)(n, o3)
  val (o4, c4) = oraculoContado(sec); reconstruirCadenaTurboAceleradaPar(4)(n, o4)
  (n, c1.get, c2.get, c3.get, c4.get)
}
consultas.forall { case (_, a, b, c, d) => a == b && b == c && c == d } // debe dar true

// --- 5. Tiempos rapidos (solo para ver que la paralela no se rompe; las tablas del
// informe las genero luego con ScalaMeter) ---
def tiempo[A](f: => A): Double = {
  val inicio = System.nanoTime()
  f
  (System.nanoTime() - inicio) / 1e6
}
val secLarga = secuenciaAleatoria(32)
val oLargo = crearOraculo(1)(secLarga)
tiempo(reconstruirCadenaTurboMejorada(32, oLargo))
tiempo(reconstruirCadenaTurboMejoradaPar(4)(32, oLargo))
tiempo(reconstruirCadenaTurboAcelerada(32, oLargo))
tiempo(reconstruirCadenaTurboAceleradaPar(4)(32, oLargo))



