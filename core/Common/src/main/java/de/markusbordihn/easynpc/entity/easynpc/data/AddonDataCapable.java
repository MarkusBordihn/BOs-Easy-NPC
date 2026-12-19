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
import java.util.Optional;
import net.minecraft.core.HolderLookup;
import net.minecraft.core.NonNullList;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.ListTag;
import net.minecraft.resources.Identifier;
import net.minecraft.util.ProblemReporter;
import net.minecraft.world.ContainerHelper;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.storage.TagValueInput;
import net.minecraft.world.level.storage.TagValueOutput;
import net.minecraft.world.level.storage.ValueInput;
import net.minecraft.world.level.storage.ValueOutput;

public interface AddonDataCapable<E extends Mob> extends EasyNPC<E> {

  String DATA_ADDON_DATA_TAG = "EasyNPCAddonData";
  String DATA_ADDON_INVENTORY_TAG = "EasyNPCAddonInventory";
  String CONTAINER_ITEMS_TAG = "Items";
  String CONTAINER_SLOT_TAG = "Slot";

  private static int getStoredSlotCount(CompoundTag inventoryTag) {
    int storedSlotCount = 0;
    ListTag itemTags = inventoryTag.getListOrEmpty(CONTAINER_ITEMS_TAG);
    for (int i = 0; i < itemTags.size(); i++) {
      int slot = itemTags.getCompoundOrEmpty(i).getByteOr(CONTAINER_SLOT_TAG, (byte) 0) & 255;
      storedSlotCount = Math.max(storedSlotCount, slot + 1);
    }
    return storedSlotCount;
  }

  private static void loadAddonInventory(
      SimpleContainer addonInventory, CompoundTag inventoryTag, HolderLookup.Provider provider) {
    NonNullList<ItemStack> items =
        NonNullList.withSize(addonInventory.getContainerSize(), ItemStack.EMPTY);
    ContainerHelper.loadAllItems(
        TagValueInput.create(ProblemReporter.DISCARDING, provider, inventoryTag), items);
    for (int slot = 0; slot < items.size(); slot++) {
      addonInventory.getItems().set(slot, items.get(slot));
    }
  }

  private static CompoundTag saveAddonInventory(
      SimpleContainer addonInventory, HolderLookup.Provider provider) {
    NonNullList<ItemStack> items =
        NonNullList.withSize(addonInventory.getContainerSize(), ItemStack.EMPTY);
    for (int slot = 0; slot < items.size(); slot++) {
      items.set(slot, addonInventory.getItem(slot));
    }
    TagValueOutput inventoryOutput =
        TagValueOutput.createWithContext(ProblemReporter.DISCARDING, provider);
    ContainerHelper.saveAllItems(inventoryOutput, items);
    return inventoryOutput.buildResult();
  }

  CompoundTag getAddonDataTag();

  void setAddonDataTag(CompoundTag addonDataTag);

  CompoundTag getAddonInventoryTag();

  void setAddonInventoryTag(CompoundTag addonInventoryTag);

  Map<Identifier, SimpleContainer> getAddonInventories();

  default CompoundTag getAddonData(Identifier addonId) {
    return this.getAddonDataTag().getCompoundOrEmpty(addonId.toString()).copy();
  }

  default void setAddonData(Identifier addonId, CompoundTag addonData) {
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

  default SimpleContainer getAddonInventory(Identifier addonId, int minimumSize) {
    SimpleContainer addonInventory = this.getAddonInventories().get(addonId);
    if (addonInventory != null) {
      return addonInventory;
    }

    CompoundTag storedInventoryTag =
        this.getAddonInventoryTag().getCompoundOrEmpty(addonId.toString());
    addonInventory =
        new SimpleContainer(Math.max(minimumSize, getStoredSlotCount(storedInventoryTag))) {
          @Override
          public void setChanged() {
            super.setChanged();
            AddonDataCapable.this.markAddonDataUpdated();
          }
        };
    loadAddonInventory(addonInventory, storedInventoryTag, this.getEntity().registryAccess());
    this.getAddonInventories().put(addonId, addonInventory);
    return addonInventory;
  }

  private void markAddonDataUpdated() {
    StatusDataCapable<E> statusData = this.getEasyNPCStatusData();
    if (statusData != null) {
      statusData.markNPCDataUpdated("addon data");
    }
  }

  default void addAdditionalAddonData(ValueOutput valueOutput) {
    HolderLookup.Provider provider = this.getEntity().registryAccess();
    CompoundTag addonInventoryTag = this.getAddonInventoryTag();
    for (Map.Entry<Identifier, SimpleContainer> addonInventory :
        this.getAddonInventories().entrySet()) {
      String addonKey = addonInventory.getKey().toString();
      if (addonInventory.getValue().isEmpty()) {
        addonInventoryTag.remove(addonKey);
      } else {
        addonInventoryTag.put(addonKey, saveAddonInventory(addonInventory.getValue(), provider));
      }
    }

    if (!this.getAddonDataTag().isEmpty()) {
      valueOutput.store(DATA_ADDON_DATA_TAG, CompoundTag.CODEC, this.getAddonDataTag().copy());
    }
    if (!addonInventoryTag.isEmpty()) {
      valueOutput.store(DATA_ADDON_INVENTORY_TAG, CompoundTag.CODEC, addonInventoryTag.copy());
    }
  }

  default void readAdditionalAddonData(ValueInput valueInput) {
    valueInput
        .read(DATA_ADDON_DATA_TAG, CompoundTag.CODEC)
        .ifPresent(addonDataTag -> this.setAddonDataTag(addonDataTag.copy()));

    Optional<CompoundTag> storedAddonInventoryTag =
        valueInput.read(DATA_ADDON_INVENTORY_TAG, CompoundTag.CODEC);
    if (storedAddonInventoryTag.isEmpty()) {
      return;
    }

    CompoundTag addonInventoryTag = storedAddonInventoryTag.get().copy();
    this.setAddonInventoryTag(addonInventoryTag);
    HolderLookup.Provider provider = this.getEntity().registryAccess();
    Iterator<Map.Entry<Identifier, SimpleContainer>> addonInventories =
        this.getAddonInventories().entrySet().iterator();
    while (addonInventories.hasNext()) {
      Map.Entry<Identifier, SimpleContainer> addonInventory = addonInventories.next();
      CompoundTag storedInventoryTag =
          addonInventoryTag.getCompoundOrEmpty(addonInventory.getKey().toString());
      if (getStoredSlotCount(storedInventoryTag) > addonInventory.getValue().getContainerSize()) {
        addonInventories.remove();
        continue;
      }
      loadAddonInventory(addonInventory.getValue(), storedInventoryTag, provider);
    }
  }
}
