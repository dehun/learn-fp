package learnfp.transformer

import learnfp.functor.Functor
import learnfp.functor.Maybe.{Just, Maybe, Nothing}
import learnfp.monad.{Monad, MonadOps}
import learnfp.functor.FunctorOps._
import learnfp.monad.MonadOps._
import learnfp.applicative.FxApplicativeOps
import learnfp.applicative.Applicative

case class MaybeT[A, M[_]](runMaybeT:M[Maybe[A]])(implicit f:Functor[M], m:Monad[M])

object MaybeT {
  implicit def maybeTFunctorInstance[M[_]](implicit f:Functor[M], m:Monad[M]) = new Functor[({type E[X] = MaybeT[X, M]})#E] {
    override def fmap[A, B](a: MaybeT[A, M])(fx: A => B): MaybeT[B, M] = {
      MaybeT {
        a.runMaybeT fmap {
          case Nothing() => Nothing[B]()
          case Just(avv) => Just(fx(avv))
        }
      }
    }
  }

  implicit def maybeTMonadInstance[M[_]](implicit f:Functor[M], m:Monad[M]) = new Monad[({type E[X] = MaybeT[X, M]})#E]() {
    override def pure[A](a: A): MaybeT[A, M] = MaybeT(m.pure(Just(a)))
    override def flatMap[A, B](a: MaybeT[A, M])(fx: A => MaybeT[B, M]): MaybeT[B, M] = {
      MaybeT {
        a.runMaybeT >>= {
          case Nothing() => m.pure(Nothing[B]())
          case Just(av) => fx(av).runMaybeT
        }
      }
    }
  }

  implicit def maybeTToMonadOps[A, M[_]](a:MaybeT[A, M])(implicit m:Monad[M], f:Functor[M]) =
    new MonadOps[A, ({type E[X] = MaybeT[X, M]})#E](a)

  implicit def maybeTApplicativeInstance[M[_]](implicit f: Functor[M], m: Monad[M], ap: Applicative[M]) = new Applicative[({type E[X] = MaybeT[X, M]})#E] {
    override def pure[A](a: A): MaybeT[A,M] = MaybeT(ap.pure(Just[A](a)))

    override def <*>[A, R](fx: MaybeT[A => R,M])(a: MaybeT[A,M]): MaybeT[R,M] = MaybeT({
      // lift operation into container with inner Maybe
      val lifted: M[Maybe[A] => Maybe[R]] = f.fmap(fx.runMaybeT)(maybeAToR => maybeA => (maybeAToR, maybeA) match {
        case (Just(aToR), Just(innerA)) => Just(aToR(innerA))
        case _ => Nothing()
      })
      // prepare operand of container as Maybe
      val operand: M[Maybe[A]] = a.runMaybeT
      // apply with outer applicative
      ap.<*>(lifted)(operand)
    })
  }

  implicit def maybeTToFxApplicativeOps[A, R, F[_]](a: MaybeT[A => R, F])(implicit applicative: Applicative[F]): FxApplicativeOps[A, R, ({type E[X] = MaybeT[X, F]})#E] = 
    new FxApplicativeOps[A, R, ({type E[X] = MaybeT[X, F]})#E](a)

  implicit def maybeTMonadTransInstance[M[_]](implicit f:Functor[M], m:Monad[M]) = new MonadTransformer[M, MaybeT] {
    override def lift[A](a: M[A]): MaybeT[A, M] = MaybeT { f.fmap(a) { av => Just(av)} }
  }

  def nothingT[A, M[_]](implicit f:Functor[M], m:Monad[M]):MaybeT[A, M] = MaybeT(m.pure(Nothing[A]()))

  def lift[A, M[_]](a:M[A])(implicit f:Functor[M], m:Monad[M]):MaybeT[A, M] = maybeTMonadTransInstance.lift(a)
}
