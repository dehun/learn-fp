package learnfp.functor

case class Reader[R, A](read: R => A)

object Reader {
  def ask[R]: Reader[R, R] = Reader(r => r)
}

object ReaderInstance {
  implicit def readerInstance[R] = new Functor[({type E[X] = Reader[R, X]})#E] {
    override def fmap[A, B](a: Reader[R, A])(fx: A => B): Reader[R, B] = Reader(r => fx(a.read(r)))
  }

  implicit def readerToFunctorOps[A, R](a: Reader[R, A]) = new FunctorOps[A, ({type E[X] = Reader[R, X]})#E](a)

  class ReaderFunctorOps[A, B](fx:A => B) {
    def `<$>`[R](a: Reader[R, A]): Reader[R, B] = a fmap fx
  }

  implicit def readerToFunctorFxOps[A, R](fx: A => R) = new ReaderFunctorOps[A, R](fx)
}
