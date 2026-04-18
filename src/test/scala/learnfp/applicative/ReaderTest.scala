package learnfp.applicative

import org.scalatest.{Matchers, WordSpecLike}

import learnfp.functor.Reader
import learnfp.functor.ReaderInstance._
import learnfp.applicative.ReaderInstance._

class ReaderTest extends WordSpecLike with Matchers {
  case class Config(host: String, port: Int, prefix: String)
  type ConfigReader[A] = Reader[Config, A]

  "reader applicative" should {
    "work" in {
      { { (prefix: String, host: String, port: Int) => s"$prefix://$host:$port" }.curried `<$>`
          Reader[Config, String](_.prefix) <*>
          Reader[Config, String](_.host) <*>
          Reader[Config, Int](_.port)
      }.read(Config("localhost", 6379, "http")) shouldBe "http://localhost:6379"
    }
  }
}
