//> using scala 2.13.18
//> using jvm temurin:17.0.7

object Foo {
  def welcome(name: String): String = {
    val salutation = "Hello, "
    salutation + name
  }
  def shout(name: String) = welcome(name).toUpperCase
  def size                = List(1).length
}
