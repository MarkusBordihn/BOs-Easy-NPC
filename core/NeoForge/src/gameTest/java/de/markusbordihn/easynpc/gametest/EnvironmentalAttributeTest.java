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

import de.markusbordihn.easynpc.data.attribute.NavigationType;
import net.minecraft.gametest.framework.GameTestHelper;

public final class EnvironmentalAttributeTest {

  private EnvironmentalAttributeTest() {}

  public static void testNoGravityIsAppliedOnPresetImport(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNoGravityIsAppliedOnPresetImport(helper, humanoid());
    helper.succeed();
  }

  public static void testNoGravityIsClearedOnPresetImport(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNoGravityIsClearedOnPresetImport(helper, humanoid());
    helper.succeed();
  }

  public static void testFloatingNPCStaysCalmAtTheSurface(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNPCFloatsCalmlyAtTheSurface(
        helper, humanoid(), NavigationType.GROUND, true);
  }

  public static void testNPCWithoutFloatStaysCalmAtTheSurface(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNPCFloatsCalmlyAtTheSurface(
        helper, humanoid(), NavigationType.GROUND, false);
  }

  public static void testFloatingAquaticNPCStaysCalmAtTheSurface(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertNPCFloatsCalmlyAtTheSurface(
        helper, humanoid(), NavigationType.AQUATIC, true);
  }

  public static void testFloatingNPCReachesTheShore(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingNPCReachesTheShore(helper, humanoid(), true);
  }

  public static void testNPCWithoutFloatReachesTheShore(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingNPCReachesTheShore(helper, humanoid(), false);
  }

  public static void testFloatingAquaticNPCFollowsThroughWater(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingAquaticNPCFollowsThroughWater(
        helper, humanoid());
  }

  public static void testFloatingAquaticNPCStaysOffLilyPads(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertFloatingAquaticNPCStaysOffLilyPads(
        helper, humanoid());
  }

  public static void testAquaticNPCAboveFloatLevelSinksAndFindsPath(GameTestHelper helper) {
    EnvironmentalAttributeTestHelper.assertAquaticNPCAboveFloatLevelSinksAndFindsPath(
        helper, humanoid());
  }
}
