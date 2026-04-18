package learnfp.transformer

import org.scalatest.{Matchers, WordSpecLike}
import learnfp.monad.MonadOps.toMonadOpsPure
import learnfp.transformer.ReaderT._
import learnfp.applicative.IdInstance._
import learnfp.applicative.MaybeInstance._

class ReaderTTest extends WordSpecLike with Matchers {
  "ReaderT" should {
    import learnfp.functor.Id
    import learnfp.functor.IdInstance._
    import learnfp.monad.IdInstance._

    "work with Id" in {
      type App[A] = ReaderT[A, Id, String]
      val result = for {
        x <- 10.pure[App]
        env <- ReaderT.ask[Id, String]
        y <- 20.pure[App]
      } yield s"$env: ${x + y}"
      result.runReaderT("config").value shouldBe "config: 30"
    }

    import learnfp.functor.Maybe._
    import learnfp.functor.MaybeInstance._
    import learnfp.monad.MaybeInstance._

    "work with maybe just" in {
      type App[A] = ReaderT[A, Maybe, String]
      val result = for {
        x <- 10.pure[App]
        env <- ReaderT.ask[Maybe, String]
        y <- 20.pure[App]
      } yield s"$env: ${x + y}"
      result.runReaderT("config").asInstanceOf[Just[String]].value shouldBe "config: 30"
    }

    "work with maybe nothing" in {
      type App[A] = ReaderT[A, Maybe, String]
      val result = for {
        x <- 10.pure[App]
        _ <- ReaderT.lift[Unit, Maybe, String](nothing[Unit]())
        env <- ReaderT.ask[Maybe, String]
      } yield env
      result.runReaderT("config").asInstanceOf[Nothing[Unit]] shouldBe nothing[Unit]()
    }

    "applicative with Id" in {
      type App[A] = ReaderT[A, Id, String]
      val ap = readerTApplicativeInstance[String, Id]
      val f = {(x: Int, y: Int) => x + y}.curried
      val result = ap.<*>(ap.<*>(ap.pure(f))(ap.pure(10)))(ap.pure(20))
      result.runReaderT("config").value shouldBe 30
    }

    "applicative with Maybe just" in {
      type App[A] = ReaderT[A, Maybe, String]
      val ap = readerTApplicativeInstance[String, Maybe]
      val f = {(x: Int, y: Int) => x + y}.curried
      val result = ap.<*>(ap.<*>(ap.pure(f))(ap.pure(10)))(ap.pure(20))
      result.runReaderT("config").asInstanceOf[Just[Int]].value shouldBe 30
    }

    "applicative with Maybe nothing" in {
      type App[A] = ReaderT[A, Maybe, String]
      val ap = readerTApplicativeInstance[String, Maybe]
      val f = {(x: Int, y: Int) => x + y}.curried
      val result = ap.<*>(ap.<*>(ap.pure(f))(ReaderT[Int, Maybe, String](_ => nothing())))(ap.pure(20))
      result.runReaderT("config").asInstanceOf[Nothing[Unit]] shouldBe nothing[Unit]()
    }

    "applicative uses same environment for all readers" in {
      type App[A] = ReaderT[A, Id, String]
      val ap = readerTApplicativeInstance[String, Id]
      val readLen = ReaderT[Int, Id, String](r => Id(r.length))
      val readUpper = ReaderT[String, Id, String](r => Id(r.toUpperCase))
      val result = ap.<*>(ap.<*>(ap.pure({(n: Int, s: String) => s"$n:$s"}.curried))(readLen))(readUpper)
      result.runReaderT("config").value shouldBe "6:CONFIG"
    }

    import learnfp.functor.State
    import learnfp.functor.State._
    import learnfp.functor.StateInstance._
    import learnfp.monad.StateInstance._

    "work with State" in {
      type StringState[A] = State[String, A]
      type App[A] = ReaderT[A, StringState, String]
      val result = for {
        x <- 10.pure[App]
        env <- ReaderT.ask[StringState, String]
        _ <- ReaderT.lift[Unit, StringState, String](State.put(s"saw: $env"))
        y <- 20.pure[App]
      } yield x + y
      val r = result.runReaderT("config").run("null")
      r._1 shouldBe "saw: config"
      r._2 shouldBe 30
    }
  }
}
