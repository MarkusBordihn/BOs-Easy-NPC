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

package de.markusbordihn.easynpc.entity.easynpc.data;

import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import java.util.Iterator;
import java.util.Map;
import net.minecraft.core.HolderLookup;
import net.minecraft.core.NonNullList;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.Tag;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.world.ContainerHelper;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.item.ItemStack;

public interface AddonDataCapable<E extends Mob> extends EasyNPC<E> {

  String DATA_ADDON_DATA_TAG = "EasyNPCAddonData";
  String DATA_ADDON_INVENTORY_TAG = "EasyNPCAddonInventory";
  String CONTAINER_ITEMS_TAG = "Items";
  String CONTAINER_SLOT_TAG = "Slot";

  private static int getStoredSlotCount(CompoundTag inventoryTag) {
    int storedSlotCount = 0;
    for (Tag itemTag : inventoryTag.getList(CONTAINER_ITEMS_TAG, Tag.TAG_COMPOUND)) {
      int slot = ((CompoundTag) itemTag).getByte(CONTAINER_SLOT_TAG) & 255;
      storedSlotCount = Math.max(storedSlotCount, slot + 1);
    }
    return storedSlotCount;
  }

  private static void loadAddonInventory(
      SimpleContainer addonInventory, CompoundTag inventoryTag, HolderLookup.Provider provider) {
    NonNullList<ItemStack> items =
        NonNullList.withSize(addonInventory.getContainerSize(), ItemStack.EMPTY);
    ContainerHelper.loadAllItems(inventoryTag, items, provider);
    for (int slot = 0; slot < items.size(); slot++) {
      addonInventory.setItem(slot, items.get(slot));
    }
  }

  private static CompoundTag saveAddonInventory(
      SimpleContainer addonInventory, HolderLookup.Provider provider) {
    NonNullList<ItemStack> items =
        NonNullList.withSize(addonInventory.getContainerSize(), ItemStack.EMPTY);
    for (int slot = 0; slot < items.size(); slot++) {
      items.set(slot, addonInventory.getItem(slot));
    }
    return ContainerHelper.saveAllItems(new CompoundTag(), items, provider);
  }

  CompoundTag getAddonDataTag();

  void setAddonDataTag(CompoundTag addonDataTag);

  CompoundTag getAddonInventoryTag();

  void setAddonInventoryTag(CompoundTag addonInventoryTag);

  Map<ResourceLocation, SimpleContainer> getAddonInventories();

  default CompoundTag getAddonData(ResourceLocation addonId) {
    return this.getAddonDataTag().getCompound(addonId.toString()).copy();
  }

  default void setAddonData(ResourceLocation addonId, CompoundTag addonData) {
    String addonKey = addonId.toString();
    CompoundTag addonDataTag = this.getAddonDataTag();
    if (addonData == null || addonData.isEmpty()) {
      if (addonDataTag.contains(addonKey)) {
        addonDataTag.remove(addonKey);
        this.markAddonDataUpdated();
      }
      return;
    }

    if (addonData.equals(addonDataTag.get(addonKey))) {
      return;
    }

    addonDataTag.put(addonKey, addonData.copy());
    this.markAddonDataUpdated();
  }

  default SimpleContainer getAddonInventory(ResourceLocation addonId, int minimumSize) {
    SimpleContainer addonInventory = this.getAddonInventories().get(addonId);
    if (addonInventory != null) {
      return addonInventory;
    }

    CompoundTag storedInventoryTag = this.getAddonInventoryTag().getCompound(addonId.toString());
    addonInventory =
        new SimpleContainer(Math.max(minimumSize, getStoredSlotCount(storedInventoryTag)));
    loadAddonInventory(addonInventory, storedInventoryTag, this.getEntity().registryAccess());
    addonInventory.addListener(changedContainer -> this.markAddonDataUpdated());
    this.getAddonInventories().put(addonId, addonInventory);
    return addonInventory;
  }

  private void markAddonDataUpdated() {
    StatusDataCapable<E> statusData = this.getEasyNPCStatusData();
    if (statusData != null) {
      statusData.markNPCDataUpdated("addon data");
    }
  }

  default void addAdditionalAddonData(CompoundTag compoundTag, HolderLookup.Provider provider) {
    CompoundTag addonInventoryTag = this.getAddonInventoryTag();
    for (Map.Entry<ResourceLocation, SimpleContainer> addonInventory :
        this.getAddonInventories().entrySet()) {
      String addonKey = addonInventory.getKey().toString();
      if (addonInventory.getValue().isEmpty()) {
        addonInventoryTag.remove(addonKey);
      } else {
        addonInventoryTag.put(addonKey, saveAddonInventory(addonInventory.getValue(), provider));
      }
    }

    if (!this.getAddonDataTag().isEmpty()) {
      compoundTag.put(DATA_ADDON_DATA_TAG, this.getAddonDataTag().copy());
    }
    if (!addonInventoryTag.isEmpty()) {
      compoundTag.put(DATA_ADDON_INVENTORY_TAG, addonInventoryTag.copy());
    }
  }

  default void readAdditionalAddonData(CompoundTag compoundTag, HolderLookup.Provider provider) {
    if (compoundTag.contains(DATA_ADDON_DATA_TAG, Tag.TAG_COMPOUND)) {
      this.setAddonDataTag(compoundTag.getCompound(DATA_ADDON_DATA_TAG).copy());
    }

    if (!compoundTag.contains(DATA_ADDON_INVENTORY_TAG, Tag.TAG_COMPOUND)) {
      return;
    }

    CompoundTag addonInventoryTag = compoundTag.getCompound(DATA_ADDON_INVENTORY_TAG).copy();
    this.setAddonInventoryTag(addonInventoryTag);
    Iterator<Map.Entry<ResourceLocation, SimpleContainer>> addonInventories =
        this.getAddonInventories().entrySet().iterator();
    while (addonInventories.hasNext()) {
      Map.Entry<ResourceLocation, SimpleContainer> addonInventory = addonInventories.next();
      CompoundTag storedInventoryTag =
          addonInventoryTag.getCompound(addonInventory.getKey().toString());
      if (getStoredSlotCount(storedInventoryTag) > addonInventory.getValue().getContainerSize()) {
        addonInventories.remove();
        continue;
      }
      loadAddonInventory(addonInventory.getValue(), storedInventoryTag, provider);
    }
  }
}
