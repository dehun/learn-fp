package learnfp.applicative

import learnfp.functor.Reader
import learnfp.functor.ReaderInstance._

object ReaderInstance {
  implicit def readerApplicativeInstance[R] = new Applicative[({type E[X] = Reader[R, X]})#E] {
    override def pure[A](a: A): Reader[R,A] = Reader(_ => a)

    override def <*>[A, B](fx: Reader[R,A => B])(a: Reader[R,A]): Reader[R,B] = Reader(r => fx.read(r)(a.read(r)))
  }

  implicit def readerToApplicativeOps[R, A, B](fx: Reader[R, A => B]) =
    new FxApplicativeOps[A, B, ({type E[X] = Reader[R, X]})#E](fx)

  class ReaderPureOps[A](a: A) {
    def pure[R]: Reader[R, A] = readerApplicativeInstance[R].pure(a)
  }
  implicit def toPureOps[A](a: A) = new ReaderPureOps[A](a)
}