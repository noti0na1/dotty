import scala.annotation.stableNull

// The setter of a `@stableNull` variable cannot implement or override another setter,
// since the variable could then be assigned nullable values through the other setter.

trait U:
  var v: String | Null

class C extends U:
  @stableNull var v: String | Null = null // error

trait V:
  def u: String | Null
  def u_=(x: String | Null): Unit

class D extends V:
  @stableNull var u: String | Null = null // error

trait W:
  def w: String | Null

class E extends W:
  @stableNull var w: String | Null = null // ok: only the getter overrides

def test(u: U): Unit =
  u.v = null // would break the invariant of `C.v`
