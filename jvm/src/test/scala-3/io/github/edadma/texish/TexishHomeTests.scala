package io.github.edadma.texish

import java.util.concurrent.{Callable, CountDownLatch, Executors, TimeUnit}

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** [[TexishHome.use]] under the parallel suites it exists for. */
class TexishHomeTests extends AnyFreeSpec with Matchers:

  "tests that change the home at the same time each see only their own" in {
    val threads = 8
    val pool    = Executors.newFixedThreadPool(threads)
    val start   = new CountDownLatch(1)
    try
      val seen = (1 to threads).map { i =>
        pool.submit(new Callable[Boolean] {
          def call(): Boolean =
            start.await()
            (1 to 50).forall { k =>
              val home = s"/home/$i/$k"
              TexishHome.use(home) {
                Thread.`yield`()
                Typesetter.home == home
              }
            }
        })
      }
      start.countDown()
      seen.map(_.get(30, TimeUnit.SECONDS)).distinct shouldBe Seq(true)
    finally pool.shutdownNow()
  }

  "the home is put back when the body throws" in {
    TexishHome.use("/outer") {
      an[IllegalStateException] should be thrownBy TexishHome.use("/inner")(throw new IllegalStateException)
      Typesetter.home shouldBe "/outer"
    }
  }
