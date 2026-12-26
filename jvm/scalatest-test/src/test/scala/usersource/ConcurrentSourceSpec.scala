/*
 * Copyright 2001-2026 Artima, Inc.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

// The files in this directory are written the way users write their tests. All of it compiles with
// ScalaTest 3.2.20, on Scala 2 and on Scala 3, so if a change to ScalaTest makes it necessary to change something
// here, that change breaks the source of users. The package is outside org.scalatest on purpose: the code here
// sees only what users see.
package usersource

import org.scalactic.source
import org.scalatest._
import org.scalatest.concurrent._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.funsuite.{AnyFunSuite, AsyncFunSuite}
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Millis, Seconds, Span}
import scala.concurrent.Future

// PatienceConfig used by its simple name, and patienceConfig overridden as a val, a lazy val and a def

class OverridePatienceValSpec extends AnyFlatSpec with Matchers with ScalaFutures with Eventually {
  implicit override val patienceConfig: PatienceConfig = PatienceConfig(timeout = Span(2, Seconds), interval = Span(5, Millis))

  "An overridden patienceConfig" should "be used by futureValue, whenReady and eventually" in {
    patienceConfig.timeout shouldBe Span(2, Seconds)
    Future.successful(1).futureValue shouldBe 1
    whenReady(Future.successful(2)) { _ shouldBe 2 }
    var tries = 0
    eventually { tries += 1; tries should be > 2 }
    tries shouldBe 3
  }
}

class OverridePatienceLazyValSpec extends AsyncFunSuite with Eventually {
  implicit override lazy val patienceConfig: PatienceConfig = PatienceConfig(timeout = scaled(Span(1, Seconds)))

  test("eventually with a Future") {
    eventually { Future(assert(patienceConfig.timeout == scaled(Span(1, Seconds)))) }
  }
}

class OverridePatienceDefSpec extends AnyFunSuite with Eventually {
  import scala.concurrent.duration._
  override implicit def patienceConfig: PatienceConfig = super.patienceConfig.copy(timeout = 5.seconds)

  test("copy keeps the interval") {
    eventually { assert(patienceConfig.timeout == Span(5, Seconds)) }
    assert(patienceConfig.interval == scaled(Span(15, Millis)))
  }
}

class DefaultPatienceValSpec extends AnyFunSuite with ScalaFutures {
  import org.scalatest.time.SpanSugar._
  implicit val defaultPatience: PatienceConfig = PatienceConfig(timeout = 5.seconds, interval = 50.millis)

  test("an implicit PatienceConfig with another name wins over the inherited one") {
    assert(Future.successful(1).futureValue == 1)
    assert(implicitly[PatienceConfig] eq defaultPatience)
  }
}

class LocalPatienceSpec extends AnyFunSuite {
  import Eventually._

  test("an implicit PatienceConfig local to a test") {
    implicit val patienceConfig: PatienceConfig = PatienceConfig(timeout = Span(1, Seconds))
    eventually { assert(implicitly[PatienceConfig].timeout == Span(1, Seconds)) }
  }
}

// PatienceConfig used through a path

object Patience {
  val slow: Eventually.PatienceConfig = Eventually.PatienceConfig(Span(3, Seconds), Span(10, Millis))
}

trait WaitHelper {
  def waitFor(condition: => Boolean)(implicit config: Eventually.PatienceConfig): Assertion =
    Eventually.eventually { Assertions.assert(condition) }
}

trait MixedInWaitHelper extends Eventually with Assertions {
  def waitUntil(condition: => Boolean)(implicit patienceConfig: PatienceConfig): Assertion = eventually { assert(condition) }
}

trait SlowPatience extends PatienceConfiguration {
  override implicit lazy val patienceConfig: PatienceConfig = PatienceConfig(timeout = Span(5, Seconds), interval = Span(10, Millis))
}

class PatienceHelpersSpec extends AnyFunSuite with WaitHelper {
  import Eventually._

  test("a helper that takes Eventually.PatienceConfig") {
    waitFor(true)
    waitFor(true)(Patience.slow)
  }
}

class MixedInPatienceHelperSpec extends AnyFunSuite with MixedInWaitHelper with SlowPatience {
  test("a helper that takes the PatienceConfig it inherits") {
    waitUntil(patienceConfig.interval == Span(10, Millis))
  }
}

// IntegrationPatience, which 3.2 users mix in behind either trait

class IntegrationPatienceEventuallySpec extends AnyFlatSpec with Eventually with IntegrationPatience {
  "eventually" should "use IntegrationPatience" in {
    eventually { assert(patienceConfig.timeout == scaled(Span(15, Seconds))) }
    assert(implicitly[PatienceConfig].timeout == scaled(Span(15, Seconds)))
  }
}

class IntegrationPatienceFuturesSpec extends AnyFlatSpec with ScalaFutures with Eventually with IntegrationPatience with Matchers {
  def poll[T](fun: => T): T = eventually(fun)

  "futureValue and whenReady" should "use IntegrationPatience" in {
    Future.successful(1).futureValue shouldBe 1
    whenReady(Future.successful(2)) { _ shouldBe 2 }
    poll(3) shouldBe 3
    implicitly[PatienceConfig].timeout shouldBe scaled(Span(15, Seconds))
  }
}

// The members of Eventually and ScalaFutures imported, in each of the ways there are

class EventuallyWildcardImportSpec extends AnyFunSuite {
  import org.scalatest.concurrent.Eventually._

  test("import Eventually._") {
    eventually { assert(1 == 1) }
    eventually(timeout(Span(1, Seconds)), interval(Span(5, Millis))) { assert(1 == 1) }
  }
}

class EventuallySelectiveImportSpec extends AnyFunSuite {
  import org.scalatest.concurrent.Eventually.eventually

  test("import Eventually.eventually") {
    eventually { assert(1 == 1) }
    Eventually.eventually { assert(1 == 1) }
  }
}

class ScalaFuturesWildcardImportSpec extends AnyFunSuite {
  import org.scalatest.concurrent.ScalaFutures._

  test("import ScalaFutures._") {
    assert(Future.successful(1).futureValue == 1)
    assert(Future.successful(1).futureValue(timeout(Span(1, Seconds)), interval(Span(5, Millis))) == 1)
    whenReady(Future.successful(1)) { x => assert(x == 1) }
    assert(Future.successful(1).isReadyWithin(Span(1, Seconds)))
  }
}

class ScalaFuturesSelectiveImportSpec extends AnyFunSuite {
  import org.scalatest.concurrent.ScalaFutures.{convertScalaFuture, whenReady}
  import org.scalatest.concurrent.Eventually.{eventually, patienceConfig}

  test("import ScalaFutures.convertScalaFuture and whenReady") {
    eventually { assert(Future.successful(1).futureValue == 1) }
    whenReady(Future.successful(1)) { x => assert(x == 1) }
    ScalaFutures.whenReady(Future.successful(1)) { x => assert(x == 1) }
  }
}

object Wait extends Eventually {
  def until(condition: => Boolean): Assertion = eventually { Assertions.assert(condition) }
}

class OwnEventuallyObjectSpec extends AnyFunSuite {
  test("an object that extends Eventually") {
    Wait.until(true)
    Wait.eventually { assert(1 == 1) }
  }
}

// spanScaleFactor overridden: the default patience must follow it

class SpanScaleFactorSpec extends AnyFlatSpec with Eventually {
  override def spanScaleFactor: Double = 10.0

  "An overridden spanScaleFactor" should "scale the default patience" in {
    assert(patienceConfig.timeout == Span(1500, Millis))
    assert(patienceConfig.interval == Span(150, Millis))
    eventually { assert(1 == 1) }
  }
}

// FutureConcept, by its simple name

trait AwaitHelper { this: Futures =>
  def await[T](future: FutureConcept[T]): T = whenReady(future)(identity)
}

class FutureConceptSpec extends AnyFunSuite with ScalaFutures with AwaitHelper {
  test("a helper that takes a FutureConcept") {
    assert(await(Future.successful(3)) == 3)
  }
}

// Positions passed on by a helper

class PositionSpec extends AnyFunSuite with ScalaFutures {
  def valueOf[T](future: Future[T])(implicit pos: source.Position): T = future.futureValue(patienceConfig, pos)

  test("futureValue with an explicit PatienceConfig and Position") {
    assert(valueOf(Future.successful(1)) == 1)
  }
}

// The names of SpanSugar

trait OwnSpans extends org.scalatest.time.SpanSugar {
  def grain: GrainOfTime = convertIntToGrainOfTime(3)
  def floatingGrain: FloatingGrainOfTime = convertFloatToGrainOfTime(1.5f)
}

class SpanSugarSpec extends AnyFunSuite with OwnSpans {
  test("the classes of SpanSugar") {
    assert(grain.seconds.toMillis == 3000)
    assert(floatingGrain.seconds == Span(1500, Millis))
  }
  test("import SpanSugar.convertIntToGrainOfTime") {
    import org.scalatest.time.SpanSugar.convertIntToGrainOfTime
    val seconds = 3
    assert(seconds.seconds.toMillis == 3000)
  }
}
