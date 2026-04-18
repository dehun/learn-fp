package learnfp.transformer


import learnfp.functor.{Functor, FunctorOps, Writer}
import learnfp.functor.FunctorOps._
import learnfp.monad.{Monad, MonadOps}
import learnfp.monad.MonadOps._
import learnfp.monoid.Monoid
import learnfp.monoid.MonoidOps._
import learnfp.functor.WriterInstance._
import learnfp.monad.WriterInstance._
import learnfp.applicative.Applicative
import learnfp.applicative.FxApplicativeOps

case class WriterT[A, M[_], W](runWriterT:() => M[(W, A)])(implicit f:Functor[M], m:Monad[M], w:Monoid[W])

object WriterT {
  implicit def writerTFunctorInstance[W, M[_]](implicit f:Functor[M], m:Monad[M], w:Monoid[W]) =
    new Functor[({type E[X] = WriterT[X, M, W]})#E] {
      override def fmap[A, B](a: WriterT[A, M, W])(fx: A => B): WriterT[B, M, W] = WriterT { () =>
        f.fmap(a.runWriterT()){ case (w, a) => (w, fx(a)) }
      }
    }

  implicit def toFunctorOps[A, M[_], W](a:WriterT[A, M, W])(implicit f:Functor[M], m:Monad[M], w:Monoid[W]):FunctorOps[A, ({type E[X] = WriterT[X, M, W]})#E] =
    new FunctorOps[A, ({type E[X] = WriterT[X, M, W]})#E](a)


  implicit def writerTMonadInstance[W, M[_]](implicit f:Functor[M], m:Monad[M], w:Monoid[W]) =
    new Monad[({type E[X] = WriterT[X, M, W]})#E]() {
      override def pure[A](a: A): WriterT[A, M, W] = WriterT { () => m.pure(w.mzero, a) }
      override def flatMap[A, B](a: WriterT[A, M, W])(fx: A => WriterT[B, M, W]): WriterT[B, M, W] = WriterT { () =>
        m.flatMap(a.runWriterT()) {
          case (aw:W, avv) =>
            f.fmap(fx(avv).runWriterT()) { case (bww, bv) =>
              (aw |+| bww, bv)
            }
        }
      }
    }

  def lift[A,M[_], W](am:M[A])(implicit f:Functor[M], m:Monad[M], w:Monoid[W]):WriterT[A, M, W] = WriterT { () =>
    f.fmap(am) { a => (w.mzero, a) }
  }

  implicit def writerTToMonadOps[A, M[_], W](a:WriterT[A, M, W])(implicit f:Functor[M], m:Monad[M], w:Monoid[W]) =
    new MonadOps[A, ({type E[X] = WriterT[X, M, W]})#E](a)


  def pure[A, M[_], W](a:A)(implicit f:Functor[M], m:Monad[M], w:Monoid[W]) = WriterT { () =>
     m.pure((w.mzero, a))
  }

  implicit def writerTApplicativeInstance[W, M[_]](implicit f:Functor[M], m:Monad[M], ap: Applicative[M], w:Monoid[W]) = 
    new Applicative[({type E[X] = WriterT[X, M, W]})#E]() {
      override def pure[A](a: A): WriterT[A,M,W] = WriterT(() => m.pure((w.mzero, a)))

      override def <*>[A, R](fx: WriterT[A => R,M,W])(a: WriterT[A,M,W]): WriterT[R,M,W] = WriterT{ () => 
          // lift operation into container with inner Writer
          val lifted: M[((W, A)) => (W, R)] = f.fmap(fx.runWriterT()){
            case (firstW, aToR) => {
              case (secondW, innerA) => (w.mappend(firstW, secondW), aToR(innerA))
            }
          }
          // prepare operand of container as Writer
          val operand: M[(W, A)] = a.runWriterT()
          // apply with outer applicative
          ap.<*>(lifted)(operand)
        }
    }

  implicit def writerTToFxApplicativeOps[A, R, M[_], W](a: WriterT[A => R, M, W])(implicit applicative: Applicative[M]): FxApplicativeOps[A, R, ({type E[X] = WriterT[X, M, W]})#E] = 
    new FxApplicativeOps[A, R, ({type E[X] = WriterT[X, M, W]})#E](a)


  implicit def writerTMonadTransInstance[A, M[_], W](implicit f:Functor[M], m:Monad[M], w:Monoid[W]) =
    new MonadTransformer[M, ({type E[X, Y[_]] = WriterT[X, Y, W]})#E] {
      override def lift[A](a: M[A]): WriterT[A, M, W] = WriterT.lift(a)
    }

  def tell[M[_], W](a:W)(implicit f:Functor[M], m:Monad[M], w:Monoid[W]):WriterT[Unit, M, W] = WriterT { () =>
    m.pure { (a, ())}
  }
}
