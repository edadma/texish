package io.github.edadma.texish

/** The one way a test sets [[Typesetter.home]].
  *
  * The home is a global of the whole process, and suites run in parallel on the JVM: two suites that each set it and
  * put it back would overwrite one another's, and the module or font one of them had installed under its own home
  * would not be found. Here only one test has the home changed at a time, and it is put back however the body ends. */
object TexishHome:
  def use[A](home: String)(body: => A): A =
    synchronized {
      val original = Typesetter.home
      Typesetter.home = home
      try body
      finally Typesetter.home = original
    }
