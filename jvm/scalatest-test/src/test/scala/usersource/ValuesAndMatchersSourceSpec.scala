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

import org.scalactic._
import org.scalatest._
import org.scalatest.enablers.Collecting
import org.scalatest.exceptions.TestFailedException
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.MatcherProducers
import org.scalatest.matchers.should.Matchers
import scala.util.{Failure, Success, Try}

class ValuesMixedInSpec extends AnyFunSuite with OptionValues with EitherValues with TryValues with PartialFunctionValues with LoneElement with AppendedClues {
  val right: Either[String, Int] = Right(1)
  val left: Either[String, Int] = Left("a")

  test("value, success, failure, valueAt and loneElement") {
    assert(Option(1).value == 1)
    assert(right.value == 1)
    assert(left.left.value == "a")
    assert(Try(1).success.value == 1)
    assert(Failure[Int](new Exception("x")).failure.exception.getMessage == "x")
    val pf: PartialFunction[Int, Int] = { case 1 => 2 }
    assert(pf.valueAt(1) == 2)
    assert(List(1).loneElement == 1)
    assert(Map(1 -> 2).loneElement == (1 -> 2))
    assert("a".loneElement == 'a')
  }
  test("values and parameters with the names of the conversions' methods") {
    val value = Option(1)
    assert(value.value == 1)
    val success = Try(3)
    assert(success.success.value == 3)
    Map("a" -> Option(1)).foreach { case (_, value) => assert(value.value == 1) }
  }
}

class ValuesImportedSpec extends AnyFunSuite {
  import org.scalatest.EitherValues._
  import org.scalatest.LoneElement._
  import org.scalatest.OptionValues._
  import org.scalatest.TryValues._

  test("OptionValues._ and EitherValues._ in one scope") {
    assert(Option(1).value == 1)
    assert((Right(1): Either[String, Int]).value == 1)
    assert((Left("a"): Either[String, Int]).left.value == "a")
    assert(Success(3).success.value == 3)
    assert(Set(1).loneElement == 1)
  }
}

class ConversionsImportedByNameSpec extends AnyFunSuite {
  import org.scalatest.EitherValues.{convertEitherToValuable, convertLeftProjectionToValuable}
  import org.scalatest.LoneElement.convertToCollectionLoneElementWrapper
  import org.scalatest.OptionValues.convertOptionToValuable
  import org.scalatest.TryValues.convertTryToSuccessOrFailure

  test("conversions imported by name") {
    assert(Option(1).value == 1)
    assert((Right(1): Either[String, Int]).value == 1)
    assert((Left("a"): Either[String, Int]).left.value == "a")
    assert(Try(1).success.value == 1)
    assert(List(1).loneElement == 1)
  }
}

// The names of the wrapper classes

trait OwnValues extends OptionValues with EitherValues with TryValues with LoneElement with AppendedClues {
  // SKIP-DOTTY-START
  // In 3.2 the wrappers of Option and Either are called Valuable in Scala 2, and OptionValuable and EitherValuable in Scala 3.
  def leftOf[L, R](either: Either[L, R]): LeftValuable[L, R] = convertLeftProjectionToValuable(either.left)
  // SKIP-DOTTY-END
  //DOTTY-ONLY def optionOf[T](opt: Option[T]): OptionValuable[T] = convertOptionToValuable(opt)
  //DOTTY-ONLY def eitherOf[L, R](either: Either[L, R]): EitherValuable[L, R] = convertEitherToValuable(either)
  def successOrFailureOf[T](theTry: Try[T]): SuccessOrFailure[T] = convertTryToSuccessOrFailure(theTry)
  def loneElementOf(list: List[Int]): LoneElementCollectionWrapper[Int, List] = convertToCollectionLoneElementWrapper(list)
  def cluefulOf[T](result: T): Clueful[T] = convertToClueful(result)
}

// SKIP-DOTTY-START
trait OwnOptionValues extends OptionValues {
  def optionOf[T](opt: Option[T]): Valuable[T] = convertOptionToValuable(opt)
}

trait OwnEitherValues extends EitherValues {
  def eitherOf[L, R](either: Either[L, R]): Valuable[L, R] = convertEitherToValuable(either)
}

class OwnValuableSpec extends AnyFunSuite with OwnOptionValues {
  test("Valuable, the Scala 2 name of the wrapper classes") {
    assert(optionOf(Option(1)).value == 1)
    object either extends OwnEitherValues
    assert(either.eitherOf(Right(1): Either[String, Int]).value == 1)
  }
}
// SKIP-DOTTY-END

class OwnValuesSpec extends AnyFunSuite with OwnValues {
  test("the wrapper classes by name") {
    assert(successOrFailureOf(Try(1)).success.value == 1)
    assert(loneElementOf(List(1)).loneElement == 1)
    assert(cluefulOf(1).withClue("clue") == 1)
  }
}

// PrivateMethodTester

class Account {
  private def fee(amount: Int, currency: String): Int = amount * 2 + currency.length
  private def owner: String = "me"
}

class PrivateMethodMixedInSpec extends AnyFunSuite with PrivateMethodTester {
  test("PrivateMethod with PrivateMethodTester mixed in") {
    val fee = PrivateMethod[Int](Symbol("fee"))
    assert((new Account invokePrivate fee(3, "ab")) == 8)
    val owner: PrivateMethod[String] = PrivateMethod[String](Symbol("owner"))
    assert(new Account().invokePrivate(owner()) == "me")
  }
}

class PrivateMethodImportedSpec extends AnyFunSuite {
  import org.scalatest.PrivateMethodTester._

  test("PrivateMethod with PrivateMethodTester imported") {
    val fee = PrivateMethod[Int](Symbol("fee"))
    assert((new Account invokePrivate fee(3, "ab")) == 8)
  }
}

// withClue in front and behind

class AppendedCluesMixedInSpec extends AnyFunSuite with Matchers with AppendedClues {
  test("withClue in both places") {
    withClue("before: ") { 1 shouldBe 1 }
    ({ 1 shouldBe 1 }) withClue "after"
    val before = intercept[TestFailedException] { withClue("before: ") { 1 shouldBe 2 } }
    before.getMessage should startWith ("before: ")
    val after = intercept[TestFailedException] { (1 shouldBe 2) withClue "after" }
    after.getMessage should endWith ("after")
  }
}

class AppendedCluesImportedSpec extends AnyFunSuite {
  import org.scalatest.AppendedClues._

  test("withClue in both places, imported") {
    withClue("before: ") { assert(1 == 1) }
    assert(1 == 1) withClue "after"
  }
}

// Equalities passed explicitly

class ExplicitEqualitySpec extends AnyFunSuite with Matchers with Explicitly {
  import StringNormalizations._
  import TolerantNumerics.tolerantDoubleEquality

  val ignoringCase: Equality[String] =
    new Equality[String] {
      def areEqual(a: String, b: Any): Boolean = a.equalsIgnoreCase(b.toString)
    }

  test("after being") {
    (List("A") should contain ("a")) (after being lowerCased)
    (List("A") should contain only "a") (after being lowerCased)
    (Set("A", "B") should contain allOf ("a", "b")) (after being lowerCased)
    (List("A") should contain theSameElementsAs List("a")) (after being lowerCased)
    (List("A") should not contain "b") (after being lowerCased)
    (List("A") should not contain oneOf ("b", "c")) (after being lowerCased)
    (Map("A" -> 1) should contain key "a") (after being lowerCased)
    (all (List("A", "a")) should equal ("a")) (after being lowerCased)
    (all (List(List("A"))) should contain ("a")) (after being lowerCased)
    ("A" shouldEqual "a") (after being lowerCased)
    ("A" should equal ("a")) (after being lowerCased)
    assert(("A" === " a ") (after being lowerCased and trimmed))
  }
  test("decided by") {
    (1.0 should equal (1.01)) (decided by tolerantDoubleEquality(0.1))
    assert((1.0 === 1.01) (decided by tolerantDoubleEquality(0.1)))
    (List("A") should contain ("a")) (decided by ignoringCase)
  }
  test("an Equality") {
    (List("A") should contain ("a")) (ignoringCase)
    ("A" should (equal ("a") and equal ("A"))) (ignoringCase)
    an [TestFailedException] should be thrownBy { (List("A") should contain ("b")) (ignoringCase) }
  }
}

// Scalactic's conversions

class ScalacticConversionsSpec extends AnyFunSuite {
  test("Tolerance imported by name") {
    import org.scalactic.Tolerance.convertNumericToPlusOrMinusWrapper
    import org.scalactic.TripleEquals._
    assert(1.0 === 1.1 +- 0.2)
  }
  test("TimesOnInt and NormMethods") {
    import org.scalactic.NormMethods._
    import org.scalactic.TimesOnInt._
    var i = 0
    5 times { i += 1 }
    3.times { i += 1 }
    assert(i == 8)
    implicit val normalization: Normalization[String] = StringNormalizations.lowerCased
    assert("ABC".norm == "abc")
  }
  test("Accumulation, with its conversions imported by name") {
    import org.scalactic.Accumulation.{convertGenTraversableOnceToCombinable, convertGenTraversableOnceToValidatable}
    val ors: List[Int Or One[String]] = List(Good(1), Good(2))
    assert(ors.combined == Good(List(1, 2)))
    def positive(i: Int): Int Or One[String] = if (i > 0) Good(i) else Bad(One(s"$i"))
    assert(List(1, -2).validatedBy(positive) == Bad(One("-2")))
  }
  test("NonEmptyString and NonEmptyMap") {
    import org.scalactic.anyvals.{NonEmptyMap, NonEmptyString}
    def nonEmpty(s: String): NonEmptyString = NonEmptyString(s)
    assert(nonEmpty("abc").theString == "abc")
    assert(List("a", "b").map(NonEmptyString(_)).map(_.theString) == List("a", "b"))
    assert(NonEmptyString.from[Char](Seq('a', 'b')) == Some(NonEmptyString("ab")))
    val unzipped: (scala.collection.immutable.Iterable[Int], scala.collection.immutable.Iterable[String]) =
      NonEmptyMap(1 -> "one", 2 -> "two").unzip[Int, String]((pair: (Int, String)) => pair)
    assert(unzipped._1.toSet == Set(1, 2))
  }
}

trait OwnTolerance extends Tolerance {
  def around(pivot: Double): PlusOrMinusWrapper[Double] = convertNumericToPlusOrMinusWrapper(pivot)
}

class OwnMatchersSpec extends AnyFunSuite with Matchers with MatcherProducers with OwnTolerance {
  val beAsIntsGreaterThan = (be > (_: Int)) compose { (s: String) => s.toInt } andThen { m => m compose { (s: String) => s.toInt } }

  test("MatcherProducers and the wrapper class of Tolerance") {
    "8" should beAsIntsGreaterThan ("7")
    1.0 shouldBe (around(1.1) +- 0.2)
  }
}

// A Collecting of one's own, and the enablers by name

class Bag[A](val elements: List[A])

object Bag {
  implicit def collectingNatureOfBag[A]: Collecting[A, Bag[A]] =
    new Collecting[A, Bag[A]] {
      def loneElementOf(bag: Bag[A]): Option[A] = if (bag.elements.size == 1) bag.elements.headOption else None
      def sizeOf(bag: Bag[A]): Int = bag.elements.size
      def genTraversableFrom(bag: Bag[A]): scala.collection.GenTraversable[A] = bag.elements
    }
}

class EnablersSpec extends AnyFunSuite with Matchers with Inspectors with LoneElement {
  import org.scalatest.enablers._

  test("a Collecting that implements genTraversableFrom") {
    forAll(new Bag(List(1, 2))) { (i: Int) => i should be > 0 }
    all (new Bag(List(1, 2))) should be > 0
    new Bag(List(1)).loneElement shouldBe 1
    implicitly[Collecting[Int, Bag[Int]]].genTraversableFrom(new Bag(List(1))).size shouldBe 1
  }
  test("enablers called by name") {
    val lowerCased = Equality.default[String]
    Containing.containingNatureOfGenTraversable[String, List](lowerCased).contains(List("a"), "a") shouldBe true
    Aggregating.aggregatingNatureOfGenTraversable[String, List](lowerCased).containsOnly(List("a"), Seq("a")) shouldBe true
    Emptiness.emptinessOfGenTraversable[Int, List].isEmpty(Nil) shouldBe true
    Size.sizeOfGenTraversable[List[Int]].sizeOf(List(1)) shouldBe 1L
    Collecting.collectingNatureOfGenTraversable[Int, List].sizeOf(List(1)) shouldBe 1
  }
}
