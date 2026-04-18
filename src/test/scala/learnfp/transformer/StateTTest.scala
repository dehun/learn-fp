package learnfp.transformer

import org.scalatest.{Matchers, WordSpecLike}

//import learnfp.functor.FunctorOps.
import learnfp.monad.MonadOps.toMonadOpsPure
import learnfp.transformer.MonadTransformer._
import learnfp.transformer.StateT._

class StateTTest extends WordSpecLike with Matchers {
  "StateT" should {

    import learnfp.functor.Id
    import learnfp.functor.IdInstance._
    import learnfp.monad.IdInstance._

    "work with Id" in {
      type App[A] = StateT[String, Id, A];
      {
        for {
          x <- 10.pure[App]
          _ <- putT[String, Id]("een")
          y <- 20.pure[App]
          _ <- putT[String, Id]("twee")
          z <- 30.pure[App]
          _ <- putT[String, Id]("drie")
        } yield { (x, y, z) }
      }.runStateT("null") shouldBe Id(("drie", (10, 20, 30)))
    }

    import learnfp.applicative.IdInstance._
    import learnfp.applicative.MaybeInstance._

    "applicative with Id" in {
      type App[A] = StateT[String, Id, A]
      val ap = stateTApplicativeInstance[String, Id]
      val f = {(x: Int, y: Int) => x + y}.curried
      val result = ap.<*>(ap.<*>(ap.pure(f))(ap.pure(10)))(ap.pure(20))
      result.runStateT("null") shouldBe Id(("null", 30))
    }

    import learnfp.functor.Maybe._
    import learnfp.functor.MaybeInstance._
    import learnfp.monad.MaybeInstance._

    "applicative with Maybe just" in {
      type App[A] = StateT[String, Maybe, A]
      val ap = stateTApplicativeInstance[String, Maybe]
      val f = {(x: Int, y: Int) => x + y}.curried
      val result = ap.<*>(ap.<*>(ap.pure(f))(ap.pure(10)))(ap.pure(20))
      result.runStateT("null") shouldBe Just(("null", 30))
    }

    "applicative with Maybe nothing" in {
      type App[A] = StateT[String, Maybe, A]
      val ap = stateTApplicativeInstance[String, Maybe]
      val f = {(x: Int, y: Int) => x + y}.curried
      val result = ap.<*>(ap.<*>(ap.pure(f))(StateT[String, Maybe, Int](_ => nothing())))(ap.pure(20))
      result.runStateT("null") shouldBe nothing[Unit]()
    }

    "work with Maybe just" in {
      type App[A] = StateT[String, Maybe, A];
      {
        for {
          x <- 10.pure[App]
          _ <- putT[String, Maybe]("een")
          y <- 20.pure[App]
          _ <- putT[String, Maybe]("twee")
          z <- 30.pure[App]
          _ <- putT[String, Maybe]("drie")
        } yield { (x, y, z) }
      }.runStateT("null") shouldBe Just(("drie", (10, 20, 30)))
    }

    "work with Maybe nothing" in {
      type App[A] = StateT[String, Maybe, A];
      {
        for {
          x <- 10.pure[App]
          _ <- putT[String, Maybe]("een")
          y <- 20.pure[App]
          _ <- putT[String, Maybe]("twee")
          z <- 30.pure[App]
          _ <- StateT.lift[String, Maybe, Unit](nothing[Unit]())
          _ <- putT[String, Maybe]("drie")
        } yield { (x, y, z) }
      }.runStateT("null") shouldBe nothing[Unit]()
    }

    import learnfp.functor.Writer
    import learnfp.functor.Writer._
    import learnfp.functor.WriterInstance._
    import learnfp.monad.WriterInstance._

    import learnfp.monoid.ListMonoid._

    "work with Writer" in {
      type StringWriter[A] = Writer[List[String], A];
      type App[A] = StateT[String, StringWriter, A];
      {
        for {
          x <- 10.pure[App]
          _ <- putT[String, StringWriter]("een")
          _ <- StateT.lift[String, StringWriter, Unit](Writer.tell[List[String]](List("one")))
          y <- 20.pure[App]
          _ <- putT[String, StringWriter]("twee")
          _ <- StateT.lift[String, StringWriter, Unit](Writer.tell[List[String]](List("two")))
          z <- 30.pure[App]
          _ <- putT[String, StringWriter]("drie")
          _ <- StateT.lift[String, StringWriter, Unit](Writer.tell[List[String]](List("three")))
        } yield { (x, y, z) }
      }.runStateT("null").run() shouldBe (List("one", "two", "three"), ("drie", (10, 20, 30)))
    }
  }
}
