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

import de.markusbordihn.easynpc.compat.CompatConstants;
import de.markusbordihn.easynpc.entity.EasyModelEntitiesEntityType;
import de.markusbordihn.easynpc.entity.ModEntityType;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.world.entity.EntityType;

public final class EasyModelEntitiesTest {

  private EasyModelEntitiesTest() {}

  private static EntityType<?> easyModelNPC() {
    return ModEntityType.getEntityType(EasyModelEntitiesEntityType.EASY_MODEL_NPC);
  }

  // Forge and Fabric register game tests unconditionally, so these tests skip themselves when
  // Easy Model Entities is missing or has an unsupported API version.
  private static boolean skipWithoutEasyModelEntities(GameTestHelper helper) {
    if (CompatConstants.MOD_EASY_MODEL_ENTITIES_LOADED) {
      return false;
    }

    helper.succeed();
    return true;
  }

  public static void testIntegrationListsExampleProfiles(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertIntegrationListsExampleProfiles(helper);
    helper.succeed();
  }

  public static void testExampleProfilesCoverEveryBodyType(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertExampleProfilesCoverEveryBodyType(helper);
    helper.succeed();
  }

  public static void testSpawnEggHasItsOwnName(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertSpawnEggHasItsOwnName(helper);
    helper.succeed();
  }

  public static void testDefaultProfileDefinesTheNPC(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertDefaultProfileDefinesTheNPC(helper, easyModelNPC());
    helper.succeed();
  }

  public static void testFloatingProfileFlies(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertFloatingProfileFlies(helper, easyModelNPC());
    helper.succeed();
  }

  public static void testAquaticProfileSwims(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertAquaticProfileSwims(helper, easyModelNPC());
    helper.succeed();
  }

  public static void testProfileSurvivesPresetImport(GameTestHelper helper) {
    if (skipWithoutEasyModelEntities(helper)) {
      return;
    }

    EasyModelEntitiesTestHelper.assertProfileSurvivesPresetImport(helper, easyModelNPC());
    helper.succeed();
  }
}
