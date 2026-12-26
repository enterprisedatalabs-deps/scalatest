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

import org.scalactic.anyvals.{PosInt, PosZInt}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop._

trait OwnConfiguration extends Configuration {
  val five: MinSuccessful = minSuccessful(5)
  val small: SizeRange = sizeRange(PosZInt(3))
  val two: Workers = workers(2)
  val params: Seq[PropertyCheckConfigParam] = List(five, small, MinSuccessful(PosInt(6)))
  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 20, maxDiscardedFactor = 4.0, minSize = 1, sizeRange = 10, workers = 1)
}

class ConfigurationSpec extends AnyFunSuite with OwnConfiguration with Matchers {
  def minSuccessfulOf(params: PropertyCheckConfigParam*)(implicit config: PropertyCheckConfiguration): Int =
    getParameter(params, config).minSuccessful.value

  test("generatorDrivenConfig overridden") {
    generatorDrivenConfig.minSuccessful.value shouldBe 20
    implicitly[PropertyCheckConfiguration].minSuccessful.value shouldBe 20
  }
  test("configuration parameters") {
    minSuccessfulOf(five, small)(generatorDrivenConfig) shouldBe 5
    minSuccessfulOf(small)(generatorDrivenConfig.copy(minSuccessful = 7)) shouldBe 7
    params should have size 3
  }
}

object OtherConfiguration extends OwnConfiguration

class ConfigurationCompanionSpec extends AnyFunSuite with Matchers {
  test("the names in the companion object") {
    val config: Configuration.PropertyCheckConfiguration = Configuration.PropertyCheckConfiguration(minSuccessful = 7)
    Configuration.getParameter(Nil, config).minSuccessful.value shouldBe 7
    Configuration.getParameter(List(Configuration.MinSuccessful(3)), config).minSuccessful.value shouldBe 3
  }
  test("a sequence of any suite's parameters") {
    val params: Seq[Configuration#PropertyCheckConfigParam] = List(OtherConfiguration.five, OtherConfiguration.two)
    val parameter = Configuration.getParameter(params, Configuration.generatorDrivenConfig)
    parameter.minSuccessful.value shouldBe 5
    parameter.workers.value shouldBe 2
  }
}
