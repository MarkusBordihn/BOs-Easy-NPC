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

import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.api.handler.EasyNPCAddonDataHandler;
import de.markusbordihn.easynpc.data.preset.PresetDataUtils;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.phys.Vec3;

public class AddonDataTestHelper {

  private static final Vec3 NPC_POSITION = new Vec3(1, 2, 1);
  private static final Vec3 SECOND_NPC_POSITION = new Vec3(1, 2, 2);
  private static final ResourceLocation ADDON_ID =
      ResourceLocation.fromNamespaceAndPath(Constants.MOD_ID, "gametest_addon");
  private static final String RANGE_TAG = "Range";
  private static final int RANGE = 42;
  private static final int ADDON_INVENTORY_SIZE = 5;
  private static final int ADDON_ITEM_SLOT = 3;

  private AddonDataTestHelper() {}

  public static void assertAddonDataIsExportedWithThePreset(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = mockEasyNPCWithAddonData(helper, entityType);
    GameTestHelpers.assertTrue(
        helper,
        "Every caller must share the same addon inventory",
        getAddonInventory(easyNPC) == getAddonInventory(easyNPC));

    EasyNPC<?> importedNPC = GameTestHelpers.mockEasyNPC(helper, entityType, SECOND_NPC_POSITION);
    importedNPC
        .getEasyNPCPresetData()
        .importPresetData(easyNPC.getEasyNPCPresetData().serializePresetData());

    GameTestHelpers.assertEquals(
        helper,
        "The addon settings are part of an exported preset",
        RANGE,
        EasyNPCAddonDataHandler.getAddonData(importedNPC, ADDON_ID).getInt(RANGE_TAG));
    GameTestHelpers.assertTrue(
        helper,
        "The addon items keep their slot in an exported preset",
        getAddonInventory(importedNPC).getItem(ADDON_ITEM_SLOT).is(Items.EMERALD));
  }

  public static void assertAddonItemsAreNotCopiedWithTheInventoryContents(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = mockEasyNPCWithAddonData(helper, entityType);

    EasyNPC<?> copiedNPC = GameTestHelpers.mockEasyNPC(helper, entityType, SECOND_NPC_POSITION);
    copiedNPC
        .getEasyNPCPresetData()
        .importPresetData(
            PresetDataUtils.removeInventoryContents(
                easyNPC.getEasyNPCPresetData().serializePresetData()));

    GameTestHelpers.assertEquals(
        helper,
        "The addon settings are kept without the inventory contents",
        RANGE,
        EasyNPCAddonDataHandler.getAddonData(copiedNPC, ADDON_ID).getInt(RANGE_TAG));
    GameTestHelpers.assertTrue(
        helper,
        "The addon items are removed with the inventory contents",
        getAddonInventory(copiedNPC).isEmpty());
  }

  private static EasyNPC<?> mockEasyNPCWithAddonData(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    CompoundTag addonData = new CompoundTag();
    addonData.putInt(RANGE_TAG, RANGE);
    GameTestHelpers.assertTrue(
        helper,
        "The addon settings are stored",
        EasyNPCAddonDataHandler.setAddonData(easyNPC, ADDON_ID, addonData));
    getAddonInventory(easyNPC).setItem(ADDON_ITEM_SLOT, new ItemStack(Items.EMERALD));
    return easyNPC;
  }

  private static SimpleContainer getAddonInventory(EasyNPC<?> easyNPC) {
    return EasyNPCAddonDataHandler.getAddonInventory(easyNPC, ADDON_ID, ADDON_INVENTORY_SIZE);
  }
}
