package learnfp.monad


import org.scalatest.{Matchers, WordSpecLike}

import learnfp.monad.MonadOps.toMonadOpsPure
import learnfp.monad.ReaderInstance._
import learnfp.functor.ReaderInstance._
import learnfp.functor.Reader
import learnfp.functor.Reader._


class ReaderTest extends WordSpecLike with Matchers {
  case class Config(host: String, port: Int, prefix: String)
  type ConfigReader[A] = Reader[Config, A]

  "reader monad" should {
    "work" in {
      val getHost: ConfigReader[String] = Reader(_.host)
      val getPort: ConfigReader[Int] = Reader(_.port)
      val getPrefix: ConfigReader[String] = Reader(_.prefix)
      val result = {
        for {
          prefix <- getPrefix
          host <- getHost
          port <- getPort
        } yield s"$prefix://$host:$port"
      }
      result.read(Config("localhost", 6379, "http")) shouldBe "http://localhost:6379"
    }
  }
}