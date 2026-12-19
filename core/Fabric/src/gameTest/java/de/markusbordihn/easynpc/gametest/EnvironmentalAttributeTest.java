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

import de.markusbordihn.easynpc.data.attribute.NavigationType;
import de.markusbordihn.easynpc.entity.ModEntityType;
import de.markusbordihn.easynpc.entity.ModNPCEntityType;
import net.fabricmc.fabric.api.gametest.v1.GameTest;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.world.entity.EntityType;

@SuppressWarnings("unused")
public class EnvironmentalAttributeTest {

  private static EntityType<?> humanoid() {
    return ModEntityType.getEntityType(ModNPCEntityType.HUMANOID);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testNoGravityIsAppliedOnPresetImport(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNoGravityIsAppliedOnPresetImport(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3")
  public void testNoGravityIsClearedOnPresetImport(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNoGravityIsClearedOnPresetImport(helper, humanoid());
    helper.succeed();
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 100)
  public void testFloatingNPCStaysCalmAtTheSurface(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNPCFloatsCalmlyAtTheSurface(
        helper, humanoid(), NavigationType.GROUND, true);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 100)
  public void testNPCWithoutFloatStaysCalmAtTheSurface(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNPCFloatsCalmlyAtTheSurface(
        helper, humanoid(), NavigationType.GROUND, false);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 100)
  public void testFloatingAquaticNPCStaysCalmAtTheSurface(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNPCFloatsCalmlyAtTheSurface(
        helper, humanoid(), NavigationType.AQUATIC, true);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 100)
  public void testFloatingNPCReachesTheShore(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingNPCReachesTheShore(helper, humanoid(), true);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 100)
  public void testNPCWithoutFloatReachesTheShore(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingNPCReachesTheShore(helper, humanoid(), false);
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 1200)
  public void testFloatingAquaticNPCFollowsThroughWater(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingAquaticNPCFollowsThroughWater(
        helper, humanoid());
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 1200)
  public void testFloatingAquaticNPCStaysOffLilyPads(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingAquaticNPCStaysOffLilyPads(
        helper, humanoid());
  }

  @GameTest(structure = "easy_npc:gametest.3x3x3", maxTicks = 300)
  public void testAquaticNPCAboveFloatLevelSinksAndFindsPath(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertAquaticNPCAboveFloatLevelSinksAndFindsPath(
        helper, humanoid());
  }
}
