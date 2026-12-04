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

import static de.markusbordihn.easynpc.gametest.GameTestEntityTypes.allay;
import static de.markusbordihn.easynpc.gametest.GameTestEntityTypes.humanoid;

import net.minecraft.gametest.framework.GameTestHelper;

public final class ObjectiveCommandTest {

  private ObjectiveCommandTest() {}

  public static void testShoulderObjectiveCommandSetsOptions(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertShoulderObjectiveCommandSetsOptions(helper, allay());
    helper.succeed();
  }

  public static void testShoulderObjectiveCommandRequiresEnabledShoulder(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertShoulderObjectiveCommandRequiresEnabledShoulder(
        helper, allay());
    helper.succeed();
  }

  public static void testPriorityCommandReachesGoalSelector(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertPriorityCommandReachesGoalSelector(helper, humanoid());
    helper.succeed();
  }

  public static void testPriorityCommandRejectsUnknownObjective(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertPriorityCommandRejectsUnknownObjective(helper, humanoid());
    helper.succeed();
  }

  public static void testRepeatedFollowCommandKeepsOneGoal(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertRepeatedFollowCommandKeepsOneGoal(helper, humanoid());
    helper.succeed();
  }

  public static void testAttackCommandAddsAndRemovesObjective(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertAttackCommandAddsAndRemovesObjective(helper, humanoid());
    helper.succeed();
  }

  public static void testAttackTypeCommandSwitchesAttackType(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertAttackTypeCommandSwitchesAttackType(helper, humanoid());
    helper.succeed();
  }

  public static void testAttackTypeCommandRejectsUnknownType(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertAttackTypeCommandRejectsUnknownType(helper, humanoid());
    helper.succeed();
  }

  public static void testAttackTypeCommandSetsSeveralAttackTypes(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertAttackTypeCommandSetsSeveralAttackTypes(helper, humanoid());
    helper.succeed();
  }

  public static void testAttackTypeCommandRejectsMeleeWithZombie(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertAttackTypeCommandRejectsMeleeWithZombie(helper, humanoid());
    helper.succeed();
  }

  public static void testAttackListCommandShowsAttackTypes(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertAttackListCommandShowsAttackTypes(helper, humanoid());
    helper.succeed();
  }

  public static void testClearTargetCommandClearsTarget(GameTestHelper helper) {
    ObjectiveCommandTestHelper.assertClearTargetCommandClearsTarget(helper, humanoid());
    helper.succeed();
  }
}
