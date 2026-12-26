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

// Written the way users write their tests: see ConcurrentSourceSpec.scala in this directory.
package usersource

import org.scalactic.source
import org.scalatest._
import org.scalatest.featurespec.AnyFeatureSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.freespec.{AnyFreeSpec, AsyncFreeSpec}
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.funsuite.{AnyFunSuite, AsyncFunSuite}
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import org.scalatest.verbs.{CanVerb, MustVerb, ShouldVerb}
import org.scalatest.wordspec.{AnyWordSpec, AsyncWordSpec}

// Shared tests, in a trait with a style as its self type

trait WordSpecBehaviors { this: AnyWordSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    "be non-empty" in { assert(list.nonEmpty) }
    "have a head" when {
      "asked" should {
        "return it" in { assert(list.headOption.isDefined) }
      }
    }
    "be ignored" ignore { fail() }
  }
}

class SharedWordSpec extends AnyWordSpec with WordSpecBehaviors {
  "A List" should { behave like nonEmptyList(List(1)) }

  "The shared tests" should {
    "be registered" in {
      assert(testNames.contains("A List should be non-empty"))
      assert(testNames.contains("A List should have a head when asked should return it"))
    }
  }
}

trait AsyncWordSpecBehaviors { this: AsyncWordSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    "be non-empty" in { assert(list.nonEmpty) }
  }
}

class SharedAsyncWordSpec extends AsyncWordSpec with AsyncWordSpecBehaviors {
  "A List" should { behave like nonEmptyList(List(1)) }
}

// SKIP-DOTTY-START
// With a free spec as the self type, this does not compile on Scala 3 with 3.2.20: see NewIn33SourceSpec.scala.
trait FreeSpecBehaviors { this: AnyFreeSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    "be non-empty" in { assert(list.nonEmpty) }
    "nested" - { "have a head" in { assert(list.headOption.isDefined) } }
  }
}

class SharedFreeSpec extends AnyFreeSpec with FreeSpecBehaviors {
  "A List should" - { behave like nonEmptyList(List(1)) }
}

trait AsyncFreeSpecBehaviors { this: AsyncFreeSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    "be non-empty" in { assert(list.nonEmpty) }
  }
}

class SharedAsyncFreeSpec extends AsyncFreeSpec with AsyncFreeSpecBehaviors {
  "A List should" - { behave like nonEmptyList(List(1)) }
}
// SKIP-DOTTY-END

trait FlatSpecBehaviors { this: AnyFlatSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    it should "be non-empty" in { assert(list.nonEmpty) }
    it should "have a head" taggedAs (tagobjects.Slow) in { assert(list.headOption.isDefined) }
    ignore should "be ignored" in { fail() }
  }
}

class SharedFlatSpec extends AnyFlatSpec with FlatSpecBehaviors {
  behavior of "A List"
  it should behave like nonEmptyList(List(1))
}

trait FunSuiteBehaviors { this: AnyFunSuite =>
  def nonEmptyList(list: => List[Int]): Unit = {
    test("non-empty") { assert(list.nonEmpty) }
    ignore("ignored") { fail() }
  }
}

class SharedFunSuite extends AnyFunSuite with FunSuiteBehaviors {
  testsFor(nonEmptyList(List(1)))
}

trait FunSpecBehaviors { this: AnyFunSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    describe("nested") { it("should be non-empty") { assert(list.nonEmpty) } }
  }
}

class SharedFunSpec extends AnyFunSpec with FunSpecBehaviors {
  describe("A List") { it should behave like nonEmptyList(List(1)) }
}

trait FeatureSpecBehaviors { this: AnyFeatureSpec =>
  def nonEmptyList(list: => List[Int]): Unit = Scenario("non-empty") { assert(list.nonEmpty) }
}

class SharedFeatureSpec extends AnyFeatureSpec with FeatureSpecBehaviors {
  Feature("A List") { ScenariosFor(nonEmptyList(List(1))) }
}

trait PropSpecBehaviors { this: AnyPropSpec =>
  def nonEmptyList(list: => List[Int]): Unit = property("non-empty") { assert(list.nonEmpty) }
}

class SharedPropSpec extends AnyPropSpec with PropSpecBehaviors {
  propertiesFor(nonEmptyList(List(1)))
}

// Tests registered from an object and from a for expression

class GeneratedWordSpec extends AnyWordSpec with Matchers {
  class Fixture(val number: Int)

  object Cases {
    def positive(n: Int): Unit = s"find $n positive" in { n should be > 0 }
  }

  "A number" should {
    List(1, 2).foreach { n => s"be $n in a fixture" in new Fixture(n) { number shouldBe n } }
    Cases.positive(3)
    for ((a, b) <- Map(1 -> 2)) s"be less than $b" in { a should be < b }
  }
}

// SKIP-DOTTY-START
// test and ignore overridden, to wrap or rename every test. In Scala 3 they are inline, and so final, in 3.2 as well.

abstract class DatabaseSuite extends AnyFunSuite {
  override protected def test(testName: String, testTags: Tag*)(testFun: => Any)(implicit pos: source.Position): Unit =
    super.test("db: " + testName, testTags: _*)(testFun)
  override protected def ignore(testName: String, testTags: Tag*)(testFun: => Any)(implicit pos: source.Position): Unit =
    super.ignore("db: " + testName, testTags: _*)(testFun)
}

class OverriddenTestSuite extends DatabaseSuite {
  test("one") { assert(testNames == Set("db: one", "db: two")) }
  ignore("two") { fail() }
}

abstract class AsyncDatabaseSuite extends AsyncFunSuite {
  override protected def test(testName: String, testTags: Tag*)(testFun: => scala.concurrent.Future[compatible.Assertion])(implicit pos: source.Position): Unit =
    super.test("db: " + testName, testTags: _*)(testFun)
  override protected def ignore(testName: String, testTags: Tag*)(testFun: => scala.concurrent.Future[compatible.Assertion])(implicit pos: source.Position): Unit =
    super.ignore("db: " + testName, testTags: _*)(testFun)
}

class OverriddenAsyncTestSuite extends AsyncDatabaseSuite {
  test("one") { assert(testNames == Set("db: one", "db: two")) }
  ignore("two") { fail() }
}
// SKIP-DOTTY-END

// Args, constructed and matched with chosenStyles

class ArgsSuite extends AnyFunSuite {
  override def run(testName: Option[String], args: Args): Status =
    args match {
      case Args(reporter, stopper, filter, configMap, distributor, tracker, chosenStyles, runTestInNewInstance, testSorter, suiteSorter) =>
        super.run(testName, Args(reporter, stopper, filter, configMap + ("answer" -> 42), distributor, tracker, chosenStyles, runTestInNewInstance, testSorter, suiteSorter))
    }

  override def withFixture(test: NoArgTest): Outcome = {
    assert(test.configMap("answer") == 42)
    super.withFixture(test)
  }

  test("chosenStyles") {
    val args = Args(reporter = new Reporter { def apply(event: events.Event): Unit = () }, chosenStyles = Set("org.scalatest.FunSuite"))
    assert(args.chosenStyles == Set("org.scalatest.FunSuite"))
    assert(args.copy(runTestInNewInstance = true).chosenStyles == args.chosenStyles)
  }
}

// The wrapper classes of the verbs

trait OwnVerbs extends ShouldVerb with MustVerb with CanVerb {
  def shouldWrapper(subject: String): StringShouldWrapperForVerb = convertToStringShouldWrapperForVerb(subject)
  def mustWrapper(subject: String): StringMustWrapperForVerb = convertToStringMustWrapperForVerb(subject)
  def canWrapper(subject: String): StringCanWrapperForVerb = convertToStringCanWrapper(subject)
}

// Tests registered from outside the suite. On Scala 2, test and ignore are protected.

//DOTTY-ONLY object OutsideRegistration {
//DOTTY-ONLY   def register(suite: AnyFunSuite): Unit = {
//DOTTY-ONLY     suite.test("registered from outside") { Assertions.assert(1 + 1 == 2) }
//DOTTY-ONLY     suite.ignore("ignored from outside") { Assertions.fail() }
//DOTTY-ONLY   }
//DOTTY-ONLY   def registerAsync(suite: AsyncFunSuite): Unit = {
//DOTTY-ONLY     suite.test("registered from outside") { scala.concurrent.Future.successful(Assertions.succeed) }
//DOTTY-ONLY     suite.ignore("ignored from outside") { scala.concurrent.Future.successful(Assertions.fail()) }
//DOTTY-ONLY   }
//DOTTY-ONLY }
//DOTTY-ONLY class OutsideRegistrationSourceSpec extends AnyFunSuite { OutsideRegistration.register(this) }
//DOTTY-ONLY class OutsideAsyncRegistrationSourceSpec extends AsyncFunSuite { OutsideRegistration.registerAsync(this) }
