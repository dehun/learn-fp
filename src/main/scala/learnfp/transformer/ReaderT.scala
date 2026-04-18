package learnfp.transformer


import learnfp.functor.{Functor, FunctorOps}
import learnfp.functor.FunctorOps._
import learnfp.monad.{Monad, MonadOps}
import learnfp.monad.MonadOps._
import learnfp.applicative.Applicative
import learnfp.applicative.FxApplicativeOps

case class ReaderT[A, M[_], R](runReaderT:R => M[A])(implicit f:Functor[M], m:Monad[M])

object ReaderT {
  implicit def readerTFuctorInstance[R, M[_]](implicit f:Functor[M], m:Monad[M]) = 
    new Functor[({type E[X] = ReaderT[X, M, R]})#E] {
      override def fmap[A, B](a: ReaderT[A,M,R])(fx: A => B): ReaderT[B,M,R] = ???
    }

  implicit def toFunctorOps[A, M[_], R](a: ReaderT[A, M, R])(implicit f:Functor[M], m:Monad[M]): FunctorOps[A, ({type E[X] = ReaderT[X, M, R]})#E] =
    new FunctorOps[A, ({type E[X] = ReaderT[X, M, R]})#E](a)

  implicit def readerTMonadInstance[R, M[_]](implicit f:Functor[M], m:Monad[M]) =
    new Monad[({type E[X] = ReaderT[X, M, R]})#E]() {
      override def pure[A](a: A): ReaderT[A, M, R] = ???
      override def flatMap[A, B](a: ReaderT[A, M, R])(fx: A => ReaderT[B, M, R]): ReaderT[B, M, R] = ???
    }

  def lift[A,M[_], R](am:M[A])(implicit f:Functor[M], m:Monad[M]): ReaderT[A, M, R] = ???

  implicit def readerTToMonadOps[A, M[_], R](a:ReaderT[A, M, R])(implicit f:Functor[M], m:Monad[M]) =
    new MonadOps[A, ({type E[X] = ReaderT[X, M, R]})#E](a)

  implicit def readerTApplicativeInstance[R, M[_]](implicit f:Functor[M], m:Monad[M], ap:Applicative[M]) = 
    new Applicative[({type E[X] = ReaderT[X, M, R]})#E]() {
      override def pure[A](a: A): ReaderT[A,M,R] = ???

      override def <*>[A, B](fx: ReaderT[A => B,M,R])(a: ReaderT[A,M,R]): ReaderT[B,M,R] = ???
    }

  implicit def readerTToFxApplicativeOps[A, RR, M[_], R](a: ReaderT[A => RR, M, R])(implicit applicative: Applicative[M]): FxApplicativeOps[A, RR, ({type E[X] = ReaderT[X, M, R]})#E] = 
    new FxApplicativeOps[A, RR, ({type E[X] = ReaderT[X, M, R]})#E](a)


  def pure[A, M[_], R](a:A)(implicit f:Functor[M], m:Monad[M]) = readerTMonadInstance[R, M].pure(a)

  implicit def readerTMonadTransInstance[A, M[_], R](implicit f:Functor[M], m:Monad[M]) =
    new MonadTransformer[M, ({type E[X, Y[_]] = ReaderT[X, Y, R]})#E] {
      override def lift[A](a: M[A]): ReaderT[A, M, R] = ReaderT.lift(a)
    }

  def ask[M[_], R](implicit f:Functor[M], m:Monad[M]): ReaderT[R, M, R] = ???
}