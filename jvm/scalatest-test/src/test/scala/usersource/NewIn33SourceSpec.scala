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

// Unlike the other files in this directory, this one is about what is new in ScalaTest 3.3. It checks that
// it can be used from outside org.scalatest.
package usersource

import org.scalactic.Prettifier
import org.scalatest.{Assertions, Fact}
import org.scalatest.Inspectors.forAll
import org.scalatest.freespec.{AnyFreeSpec, AsyncFreeSpec}
import org.scalatest.funsuite.AnyFunSuite

class NewIn33SourceSpec extends AnyFunSuite {
  // On Scala 3, forAll does not find the InspectorAsserting of Fact.
  // SKIP-DOTTY-START
  test("forAll with a Fact") {
    val fact: Fact = forAll(List(1, 2)) { x => Fact.Yes(s"$x", Prettifier.default): Fact }
    assert(fact.isYes)
  }
  // SKIP-DOTTY-END
  test("import JavaFutures._") {
    import org.scalatest.concurrent.JavaFutures._
    val future = java.util.concurrent.CompletableFuture.completedFuture("hi")
    assert(future.futureValue == "hi")
  }
}

// Shared tests in a trait with a free spec as its self type. With 3.2.20 they compile on Scala 2 only.

trait NewFreeSpecBehaviors { this: AnyFreeSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    "A list" - {
      "is non-empty" in { Assertions.assert(list.nonEmpty) }
      "is ignored" ignore { Assertions.fail() }
    }
  }
}

class NewSharedFreeSpec extends AnyFreeSpec with NewFreeSpecBehaviors {
  nonEmptyList(List(1))
}

trait NewAsyncFreeSpecBehaviors { this: AsyncFreeSpec =>
  def nonEmptyList(list: => List[Int]): Unit = {
    "A list" - {
      "is non-empty" in { Assertions.assert(list.nonEmpty) }
    }
  }
}

class NewSharedAsyncFreeSpec extends AsyncFreeSpec with NewAsyncFreeSpecBehaviors {
  nonEmptyList(List(1))
}
