// Flow typing can be used in local definitions that are referred before their
// definition, as long as these references are after the facts are established.

def test1(x: String | Null): Int =
  if x == null then return 0
  z
  def y: Int = x.length // ok: z is only referred after the fact "x != null"
  def z: Int = y
  y
