package learnfp.transformer

import learnfp.functor.{Functor, FunctorOps, Id}
import learnfp.monad.{Monad, MonadOps, MonadOpsPure}
import learnfp.applicative.Applicative
import learnfp.applicative.FxApplicativeOps

case class IdT[A, F[_]](runIdT:F[Id[A]])

object IdT {
  implicit def idtFunctorInstance[F[_]](implicit outerFunctor:Functor[F]) = new Functor[({type E[X] = IdT[X, F]})#E] {
    override def fmap[A, B](a: IdT[A, F])(fx: A => B): IdT[B, F] = ???
  }

  implicit def idtToFunctorOps[A, F[_]](a: IdT[A, F])(implicit f: Functor[F]): FunctorOps[A, ({type E[X] = IdT[X, F]})#E] = 
    new FunctorOps[A, ({type E[X] = IdT[X, F]})#E](a)

  implicit def idtMonadInstance[M[_]](implicit outerMonad:Monad[M], outerFunctor:Functor[M]) = new Monad[({type E[X] = IdT[X, M]})#E] {
    override def pure[A](a: A): IdT[A, M] = ???
    override def flatMap[A, B](a: IdT[A, M])(fx: A => IdT[B, M]): IdT[B, M] = ???
  }

  implicit def idtToMonadOps[A, M[_]](a:IdT[A, M])(implicit m:Monad[M], f:Functor[M]) =
    new MonadOps[A, ({type E[X] = IdT[X, M]})#E](a)

  implicit def idtApplicativeInstance[M[_]](implicit outerApplicative: Applicative[M], outerFunctor: Functor[M]) = new Applicative[({type E[X] = IdT[X, M]})#E] {
    override def pure[A](a: A): IdT[A,M] = ???

    override def <*>[A, R](fx: IdT[A => R,M])(a: IdT[A,M]): IdT[R,M] = ???
  }

  implicit def idtToFxApplicativeOps[A, R, F[_]](a: IdT[A => R, F])(implicit applicative: Applicative[F]): FxApplicativeOps[A, R, ({type E[X] = IdT[X, F]})#E] = 
    new FxApplicativeOps[A, R, ({type E[X] = IdT[X, F]})#E](a)

  implicit def idtMonadTransInstance[M[_]](implicit m:Monad[M], f:Functor[M]) = new MonadTransformer[M, IdT] {
    override def lift[A](a: M[A]): IdT[A, M] = ???
  }

  def lift[A, M[_]](a:M[A])(implicit f:Functor[M], m:Monad[M]):IdT[A, M] = idtMonadTransInstance[M].lift(a)
}
