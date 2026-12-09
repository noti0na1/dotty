import scala.language.unsafeNulls
import scala.annotation.stableNull

// A `@stableNull` variable can only be assigned values of its non-nullable type.
// Under `unsafeNulls`, nullable types are treated as non-nullable, so, as for any
// variable of a non-nullable type, nullable values can be assigned.

class A:
  @stableNull var s: String | Null = null

  def assign(x: String | Null): Unit =
    s = x.nn
    s = x
    s = null
    this.s = x
    s_=(x)

def outside(a: A, x: String | Null): Unit =
  a.s = x
  a.s = null
  a.s_=(null)
