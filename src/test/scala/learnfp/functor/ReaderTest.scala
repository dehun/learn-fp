package learnfp.functor

import org.scalatest.{Matchers, WordSpecLike}
import learnfp.functor.Reader._
import learnfp.functor.ReaderInstance._

class ReaderTest extends WordSpecLike with Matchers {
  "reader functor" should {
    "work" in {
      { Reader[String, Int](r => r.toInt + 2) fmap {x:Int => x * 20} }.read("6") shouldBe 160
    }
    "obey identity" in {
      { Reader[String, Int](r => r.toInt + 2) fmap identity }.read("20") shouldBe 22
    }
    "obey composition" in {
      val input = "100"
      val f = {x:Int => x - 1}
      val g = {x:Int => x * 3}
      val a = { Reader[String, Int](r => r.toInt + 2) fmap f fmap g}
      {a fmap f fmap g}.read(input) shouldBe {a fmap (f andThen g)}.read(input)
    }
  }
}