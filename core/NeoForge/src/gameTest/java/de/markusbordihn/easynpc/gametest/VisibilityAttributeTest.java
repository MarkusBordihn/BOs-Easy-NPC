/*
 * Copyright 2026 Markus Bordihn
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software and
 * associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all copies or
 * substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT
 * NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.gametest;

import static de.markusbordihn.easynpc.gametest.GameTestEntityTypes.humanoid;

import net.minecraft.gametest.framework.GameTestHelper;

public final class VisibilityAttributeTest {

  private VisibilityAttributeTest() {}

  public static void testNightVisibilityIsRespected(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertNightVisibilityIsRespected(helper, humanoid());
    helper.succeed();
  }

  public static void testOwnerDoesNotOverrideNightVisibility(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertOwnerDoesNotOverrideNightVisibility(helper, humanoid());
    helper.succeed();
  }

  public static void testOwnerVisibilityIsRespected(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertOwnerVisibilityIsRespected(helper, humanoid());
    helper.succeed();
  }

  public static void testGameModeVisibilityIsRespected(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertGameModeVisibilityIsRespected(helper, humanoid());
    helper.succeed();
  }

  public static void testPreviewResolvesSimulatedDayTime(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertPreviewResolvesSimulatedDayTime(helper, humanoid());
    helper.succeed();
  }

  public static void testMainVisibilityIsRespected(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertMainVisibilityIsRespected(helper, humanoid());
    helper.succeed();
  }

  public static void testVisibilityConditionsAreEvaluatedPerPlayer(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertVisibilityConditionsAreEvaluatedPerPlayer(
        helper, humanoid());
    helper.succeed();
  }

  public static void testEmptyVisibilityConditionsKeepNPCVisible(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertEmptyVisibilityConditionsKeepNPCVisible(helper, humanoid());
    helper.succeed();
  }

  public static void testUnsupportedVisibilityConditionsAreIgnored(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertUnsupportedVisibilityConditionsAreIgnored(
        helper, humanoid());
    helper.succeed();
  }

  public static void testVisibilityConditionsSurviveSaveAndLoad(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertVisibilityConditionsSurviveSaveAndLoad(helper, humanoid());
    helper.succeed();
  }

  public static void testStopSeenByPlayerDropsCachedVisibility(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertStopSeenByPlayerDropsCachedVisibility(helper, humanoid());
    helper.succeed();
  }

  public static void testInvalidNameVisibilityIsReportedOnce(GameTestHelper helper) {
    VisibilityAttributeTestHelper.assertInvalidNameVisibilityIsReportedOnce(helper, humanoid());
    helper.succeed();
  }
}
