import scala.annotation.stableNull

// `@stableNull` variables can only be assigned non-nullable values.
// Hence, once they are known to be non-null, they stay non-null,
// and they can be tracked by flow typing everywhere.

class Node(val value: Int, @stableNull var next: Node | Null)

class A:
  @stableNull var s: String | Null = null
  @stableNull private var cache: Array[Int] | Null = null

  def update(): Unit = s = "updated"

  def getS: String =
    if s == null then s = ""
    s

  // The fact survives calls which may assign `s`, since they cannot set it to null
  def length: Int =
    if s != null then
      update()
      s.length
    else 0

  // Facts can be used in closures and nested methods
  def inClosure: Int =
    if s != null then
      val f = () => s.length
      def g: Int = s.length
      f() + g
    else 0

  def getCache: Array[Int] =
    if cache == null then cache = new Array[Int](10)
    cache

def stablePrefix(a: A): String =
  if a.s == null then
    a.s = ""
  a.update()
  a.s

def copyFrom(a: A, b: A, t: String | Null): Unit =
  if b.s != null then a.s = b.s // b.s is known to be non-null
  if t != null then a.s = t
  a.s = t.nn
  a.s = if t == null then "" else t

def nodes(n: Node, m: Node): Int =
  n.next = m
  if n.next != null then n.next.value else -1

class Box[T]:
  @stableNull var elem: T | Null = null
  def set(x: T): Unit = elem = x
  def get: T = if elem != null then elem else throw new NoSuchElementException

trait HasName:
  @stableNull var name: String | Null = null
  def nameLength: Int = if name != null then name.length else 0

class Named extends HasName:
  def init(): Unit = name = "named"

// Local variables
def localAssignedInClosure(): Int =
  @stableNull var x: String | Null = null
  def init(): Unit = x = "init" // assignments in closures are fine, as long as they are non-null
  init()
  if x != null then
    def f: Int = x.length // uses in nested methods are fine
    val g = () => x.length
    init()
    val y: String = x
    f + g() + y.length
  else 0

def localInLoop(xs: List[String]): Int =
  @stableNull var x: String | Null = null
  x = "start"
  var n = 0
  while n < xs.length do
    n += x.length // x is not retracted by the loop, since it can only be assigned non-null values
    x = x + "a"
  n

def byName(x: => String): String = x

def localByName(): String =
  @stableNull var x: String | Null = null
  x = "a"
  byName(x) // the fact is still valid when the by-name argument is evaluated

def lazyInit(): String =
  @stableNull var x: String | Null = null
  lazy val y: String =
    if x == null then x = "y"
    x
  y

def localCheckInClosure(): () => Int =
  @stableNull var x: String | Null = null
  val f = () => if x != null then x.length else 0 // the check is in the closure
  x = "a"
  f

def localNestedClosures(): () => () => Int =
  @stableNull var x: String | Null = null
  if x == null then x = "a"
  () => () => x.length

def localForwardRefAfterCheck(): Int =
  @stableNull var x: String | Null = null
  if x == null then x = "a"
  g()
  def f(): Int = x.length // ok: g is only referred to after the check
  def g(): Int = f()
  0

def localTry(): Int =
  @stableNull var x: String | Null = null
  if x == null then x = "a"
  try
    x = "b"
    x.length
  catch case _: Exception => x.length // not retracted by the assignment in the try block
  finally x.length
