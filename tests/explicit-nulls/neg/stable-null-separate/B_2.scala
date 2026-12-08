// The `@stableNull` annotation is preserved in TASTy

def test(a: A, x: String | Null): Int =
  a.s = x // error
  a.s_=(x) // error
  a.s = "ok"
  if a.s != null then
    a.update()
    a.s.length // ok: a.s is tracked
  else 0
