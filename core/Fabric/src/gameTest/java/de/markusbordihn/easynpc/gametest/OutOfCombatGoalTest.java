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

import de.markusbordihn.easynpc.entity.ModEntityType;
import de.markusbordihn.easynpc.entity.ModNPCEntityType;
import net.fabricmc.fabric.api.gametest.v1.GameTest;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.world.entity.EntityType;

@SuppressWarnings("unused")
public class OutOfCombatGoalTest {

  private static EntityType<?> humanoid() {
    return ModEntityType.getEntityType(ModNPCEntityType.HUMANOID);
  }

  private static EntityType<?> slime() {
    return ModEntityType.getEntityType(ModNPCEntityType.SLIME);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testIdleObjectivesPauseInCombat(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertIdleObjectivesPauseInCombat(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testOutOfCombatGoalWaitsForCombatCooldown(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertOutOfCombatGoalWaitsForCombatCooldown(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testLookAtTargetGoalFacesTarget(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertLookAtTargetGoalFacesTarget(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testMoveBackToHomeGoalWaitsForIdleTime(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertMoveBackToHomeGoalWaitsForIdleTime(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testFollowGoalWaitsBetweenStopAndResumeDistance(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowGoalWaitsBetweenStopAndResumeDistance(
        helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testFollowGoalWaitsWhileTargetIsUnreachable(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowGoalWaitsWhileTargetIsUnreachable(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 300)
  public void testFollowerClimbsStepAfterJumpIsEnabledAgain(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowerClimbsStepAfterJumpIsEnabledAgain(helper, humanoid());
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testMoveBackToHomeIgnoresHeightOnlyWithHoverHeight(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertMoveBackToHomeIgnoresHeightOnlyWithHoverHeight(
        helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testWalkingMoveControlTurnsInSmallSteps(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertWalkingMoveControlTurnsInSmallSteps(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testFollowGoalEndsWhenAnotherTargetIsCloser(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertFollowGoalEndsWhenAnotherTargetIsCloser(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testJumpingNPCKeepsJumpingTowardsItsTarget(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertJumpingNPCKeepsJumpingTowardsItsTarget(helper, slime());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testJumpMoveControlFollowsWantedPosition(GameTestHelper helper) {
    OutOfCombatGoalTestHelper.assertJumpMoveControlFollowsWantedPosition(helper, slime());
    helper.succeed();
  }
}
