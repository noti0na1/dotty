import scala.annotation.stableNull

class A:
  @stableNull var s: String | Null = null
  def update(): Unit = s = "updated"
