package scala.annotation

import language.experimental.captureChecking

/** An annotation for mutable variables and fields (`var`s) that makes them trackable for
 *  nullability by flow typing under explicit nulls.
 *
 *  Normally, a mutable field (or a local variable that is captured by a closure) is not
 *  tracked by flow typing, since it could be set back to `null` between a null check and a
 *  later use. A `@stableNull` variable can only be assigned non-nullable values: its initial
 *  value may be `null`, but every later assignment must have a non-nullable type, which the
 *  compiler checks. As a consequence, once such a variable is non-null, it stays non-null,
 *  so a null check can be relied on anywhere afterwards: across method calls, inside
 *  closures and in nested methods. A field is tracked when it is accessed through a stable
 *  prefix.
 *
 *  {{{
 *  class A:
 *    @stableNull var s: String | Null = null
 *
 *    def getS: String =
 *      if s == null then s = "initialized"
 *      s // s: String
 *
 *    def reset(): Unit =
 *      s = null // error: a @stableNull variable can only be assigned non-nullable values
 *  }}}
 *
 *  The annotation can only be used on concrete mutable variables and fields, and the setter
 *  of a `@stableNull` field cannot override or implement another setter.
 *  See `tests/explicit-nulls/pos/stable-null.scala` for more examples.
 */
final class stableNull extends StaticAnnotation
