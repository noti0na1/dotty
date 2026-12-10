import scala.annotation.stableNull

// `@stableNull` variables can only be assigned non-nullable values: for assignments
// and setter calls, a `@stableNull` variable of type `T | Null` behaves like one of type `T`.

class A:
  @stableNull var s: String | Null = null
  var t: String | Null = null

  def reset(): Unit =
    s = null // error

  def assign(x: String | Null): Unit =
    s = x // error
    this.s = x // error
    s = if x == null then "" else x // ok
    s = if x == null then null else x // error
    t = null // ok: t is not @stableNull

  def setter(x: String | Null): Unit =
    s_=(x) // error
    this.s_=("") // ok

  def notStable(): Int =
    if t != null then t.length else 0 // error: t is not tracked

def outside(a: A, x: String | Null): Unit =
  a.s = x // error
  a.s = null // error
  a.s = "ok"

class Box[T]:
  @stableNull var elem: T | Null = null
  def reset(): Unit = elem = null // error
  def set(x: T | Null): Unit = elem = x // error

def local(): Unit =
  @stableNull var x: String | Null = null
  val f = () => x = null // error
  def g(y: String | Null): Unit = x = y // error
  x = "a" // ok

// A local `@stableNull` variable is only known to be non-null in code that runs after the check
def localBeforeCheck(): Unit =
  @stableNull var x: String | Null = null
  val f = () => x.length // error: f is created before x is known to be non-null
  def g: Int = x.length // error
  x = "a"
  val h = () => x.length // ok
  def k: Int = x.length // ok

def localForwardRef(): Int =
  @stableNull var x: String | Null = null
  g()
  x = "a"
  def f(): Int = x.length // error: f is called by g, which is called before x is assigned
  def g(): Int = f()
  0

// Placement
def placement(): Unit =
  @stableNull val a: String | Null = null // error
  @stableNull lazy val b: String | Null = null // error
  @stableNull def c: String | Null = null // error
  ()

def param(@stableNull x: String | Null): Unit = () // error

class P1(@stableNull val x: String | Null) // error
class P2(@stableNull x: String | Null) // error
class P3(@stableNull var x: String | Null) // ok
case class P4(@stableNull var x: String | Null) // ok

def caseClass(p: P4): P4 =
  p.x = null // error
  p.copy(x = null) // ok: initialization

trait Abstract:
  @stableNull var abs: String | Null // error
