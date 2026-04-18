package learnfp.transformer

import learnfp.functor.{Functor, FunctorOps, State}
import learnfp.functor.FunctorOps._
import learnfp.functor.StateInstance._
import learnfp.monad.{Monad, MonadOps}
import learnfp.monad.MonadOps._
import learnfp.monad.StateInstance._
import learnfp.applicative.Applicative
import learnfp.applicative.FxApplicativeOps

case class StateT[S, M[_], A](runStateT: S => M[(S, A)])(implicit m:Monad[M])

object StateT {
  implicit def stateTFunctorInstance[S, M[_]](implicit f:Functor[M], m:Monad[M]) = new Functor[({type E[X] = StateT[S, M, X]})#E] {
    override def fmap[A, B](a: StateT[S, M, A])(fx: A => B): StateT[S, M, B] = StateT { s =>
      f.fmap(a.runStateT(s)) { case (ns, na) => (ns, fx(na))}
    }
  }

  implicit def stateTToFunctorOps[S, M[_], A](a:StateT[S, M, A])(implicit f:Functor[M], m:Monad[M]) =
    new FunctorOps[A, ({type E[X] = StateT[S, M, X]})#E](a)

  implicit def stateTMonadInstance[S, M[_]](implicit f:Functor[M], m:Monad[M]) = new Monad[({type E[X] = StateT[S, M, X]})#E] {
    override def pure[A](a: A): StateT[S, M, A] = StateT { s => m.pure((s, a)) }
    override def flatMap[A, B](a: StateT[S, M, A])(fx: A => StateT[S, M, B]): StateT[S, M, B] = StateT { os =>
      a.runStateT(os) >>= { case (ns, na) =>
        fx(na).runStateT(ns)
      }
    }
  }

  implicit def stateTToMonadOps[S, M[_], A](a:StateT[S, M, A])(implicit f:Functor[M], m:Monad[M]) =
    new MonadOps[A, ({type E[X] = StateT[S, M, X]})#E](a)

  implicit def stateTApplicativeInstance[S, M[_]](implicit f:Functor[M], m:Monad[M], ap: Applicative[M]) = 
    new Applicative[({type E[X] = StateT[S, M, X]})#E]() {
      override def pure[A](a: A): StateT[S,M,A] = StateT(m.pure(_, a))

      override def <*>[A, R](fx: StateT[S,M,A => R])(a: StateT[S,M,A]): StateT[S,M,R] = StateT { s => 
        // lift operation into container with inner State
        val lifted: M[A => (S, R)] = f.fmap(fx.runStateT(s)){
          case (newState, aToR) => (innerA: A) => (newState, aToR(innerA))
        }
        // prepare operand of container as State
        val operand: M[A] = f.fmap(a.runStateT(s))(_._2)
        // apply with outer applicative
        ap.<*>(lifted)(operand)
      }
    }

  implicit def idtToFxApplicativeOps[S, M[_], A, R](a: StateT[S, M, A => R])(implicit applicative: Applicative[M]): FxApplicativeOps[A, R, ({type E[X] = StateT[S, M, X]})#E] = 
    new FxApplicativeOps[A, R, ({type E[X] = StateT[S, M, X]})#E](a)

  implicit def stateTMonadTransformerInstance[S, M[_]](implicit f:Functor[M], m:Monad[M]) =
    new MonadTransformer[M, ({type E[X, Y[_]] = StateT[S, Y, X]})#E] {
      override def lift[A](a: M[A]): StateT[S, M, A] = {
        StateT {s => f.fmap(a) {na => (s, na)}}
      }
    }

  implicit def stateTToMonadTransOps[S, M[_], A](a:M[A])(implicit m:Monad[M]) = new MonadTransOps[A, M](a)

  def lift[S, M[_], A](a:M[A])(implicit f:Functor[M], m:Monad[M]) = stateTMonadTransformerInstance[S, M].lift(a)

  def putT[S, M[_]](s:S)(implicit m:Monad[M]):StateT[S, M, Unit] = StateT {os:S => m.pure(s, ())}
  def getT[S, M[_]](implicit m:Monad[M]):StateT[S, M, S] = StateT {s:S => m.pure(s, s)}
}

