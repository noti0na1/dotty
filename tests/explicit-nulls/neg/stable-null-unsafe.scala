import scala.language.unsafeNulls
import scala.annotation.stableNull

// Under `unsafeNulls`, nullable types are treated as non-nullable,
// but `@stableNull` variables still cannot be assigned `null`.

class A:
  @stableNull var s: String | Null = null
  var t: String | Null = null

  def reset(): Unit =
    s = null // error
    this.s = null // error
    s_=(null) // error
    t = null // ok

  def assign(x: String | Null): Unit =
    s = x.nn // ok
    s = x // ok: `String | Null` is treated as `String` under `unsafeNulls`

def outside(a: A): Unit =
  a.s = null // error
