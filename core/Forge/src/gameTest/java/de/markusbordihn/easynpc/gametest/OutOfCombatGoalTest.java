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
import static de.markusbordihn.easynpc.gametest.GameTestEntityTypes.slime;

import net.minecraft.gametest.framework.GameTestHelper;

public final class OutOfCombatGoalTest {

  private OutOfCombatGoalTest() {}

  public static void testIdleObjectivesPauseInCombat(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertIdleObjectivesPauseInCombat(helper, humanoid());
    helper.succeed();
  }

  public static void testOutOfCombatGoalWaitsForCombatCooldown(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertOutOfCombatGoalWaitsForCombatCooldown(helper, humanoid());
    helper.succeed();
  }

  public static void testLookAtTargetGoalFacesTarget(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertLookAtTargetGoalFacesTarget(helper, humanoid());
    helper.succeed();
  }

  public static void testMoveBackToHomeGoalWaitsForIdleTime(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertMoveBackToHomeGoalWaitsForIdleTime(helper, humanoid());
    helper.succeed();
  }

  public static void testFollowGoalWaitsBetweenStopAndResumeDistance(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowGoalWaitsBetweenStopAndResumeDistance(
        helper, humanoid());
    helper.succeed();
  }

  public static void testFollowGoalWaitsWhileTargetIsUnreachable(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowGoalWaitsWhileTargetIsUnreachable(helper, humanoid());
    helper.succeed();
  }

  public static void testFollowerClimbsStepAfterJumpIsEnabledAgain(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowerClimbsStepAfterJumpIsEnabledAgain(helper, humanoid());
  }

  public static void testMoveBackToHomeIgnoresHeightOnlyWithHoverHeight(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertMoveBackToHomeIgnoresHeightOnlyWithHoverHeight(
        helper, humanoid());
    helper.succeed();
  }

  public static void testWalkingMoveControlTurnsInSmallSteps(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertWalkingMoveControlTurnsInSmallSteps(helper, humanoid());
    helper.succeed();
  }

  public static void testFollowGoalEndsWhenAnotherTargetIsCloser(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowGoalEndsWhenAnotherTargetIsCloser(helper, humanoid());
    helper.succeed();
  }

  public static void testJumpingNPCKeepsJumpingTowardsItsTarget(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertJumpingNPCKeepsJumpingTowardsItsTarget(helper, slime());
    helper.succeed();
  }

  public static void testJumpMoveControlFollowsWantedPosition(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertJumpMoveControlFollowsWantedPosition(helper, slime());
    helper.succeed();
  }
}
