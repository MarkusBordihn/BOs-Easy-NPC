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

package de.markusbordihn.easynpc.entity.easynpc;

import de.markusbordihn.easynpc.data.attribute.NavigationType;
import de.markusbordihn.easynpc.data.server.ServerEntityData;
import de.markusbordihn.easynpc.data.status.StatusDataType;
import de.markusbordihn.easynpc.data.synched.SynchedDataIndex;
import de.markusbordihn.easynpc.data.synched.SynchedEntityData;
import de.markusbordihn.easynpc.data.ticker.TickerType;
import de.markusbordihn.easynpc.entity.easynpc.data.InventoryDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.handlers.BossBarHandler;
import de.markusbordihn.easynpc.server.player.FakePlayer;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.Map;
import net.minecraft.core.BlockPos;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.network.syncher.EntityDataAccessor;
import net.minecraft.resources.Identifier;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.item.trading.MerchantOffers;

public final class EasyNPCRuntimeState {

  private final EnumMap<TickerType, Integer> tickers = new EnumMap<>(TickerType.class);
  private final Map<Identifier, Integer> customTickers = new HashMap<>();
  private final EnumMap<StatusDataType, Boolean> statusDataFlags =
      new EnumMap<>(StatusDataType.class);
  private final EnumMap<StatusDataType, Long> statusDataTimestamps =
      new EnumMap<>(StatusDataType.class);
  private final BossBarHandler bossBarHandler = new BossBarHandler();
  private final SimpleContainer inventory;
  private final Map<Identifier, SimpleContainer> addonInventories = new HashMap<>();
  private final SynchedEntityData synchedEntityData;
  private CompoundTag addonDataTag = new CompoundTag();
  private CompoundTag addonInventoryTag = new CompoundTag();
  private ServerEntityData serverEntityData;
  private MerchantOffers merchantTradingOffers;
  private FakePlayer fakePlayer;
  private NavigationType appliedNavigationType;
  private int npcDataVersion = EasyNPC.LEGACY_NPC_DATA_VERSION;

  public EasyNPCRuntimeState(
      Entity entity,
      Map<SynchedDataIndex, EntityDataAccessor<?>> entityDataAccessorMap,
      Runnable onInventoryChanged) {
    this.synchedEntityData = new SynchedEntityData(entity, entityDataAccessorMap);
    this.inventory =
        new SimpleContainer(InventoryDataCapable.INVENTORY_SIZE) {
          @Override
          public void setChanged() {
            super.setChanged();
            onInventoryChanged.run();
          }
        };
  }

  public EnumMap<TickerType, Integer> getTickers() {
    return this.tickers;
  }

  public Map<Identifier, Integer> getCustomTickers() {
    return this.customTickers;
  }

  public EnumMap<StatusDataType, Boolean> getStatusDataFlags() {
    return this.statusDataFlags;
  }

  public EnumMap<StatusDataType, Long> getStatusDataTimestamps() {
    return this.statusDataTimestamps;
  }

  public BossBarHandler getBossBarHandler() {
    return this.bossBarHandler;
  }

  public SimpleContainer getInventory() {
    return this.inventory;
  }

  public Map<Identifier, SimpleContainer> getAddonInventories() {
    return this.addonInventories;
  }

  public CompoundTag getAddonDataTag() {
    return this.addonDataTag;
  }

  public void setAddonDataTag(CompoundTag addonDataTag) {
    this.addonDataTag = addonDataTag;
  }

  public CompoundTag getAddonInventoryTag() {
    return this.addonInventoryTag;
  }

  public void setAddonInventoryTag(CompoundTag addonInventoryTag) {
    this.addonInventoryTag = addonInventoryTag;
  }

  public SynchedEntityData getSynchedEntityData() {
    return this.synchedEntityData;
  }

  public ServerEntityData getServerEntityData() {
    return this.serverEntityData;
  }

  public void setServerEntityData(ServerEntityData serverEntityData) {
    this.serverEntityData = serverEntityData;
  }

  public MerchantOffers getMerchantTradingOffers() {
    return this.merchantTradingOffers;
  }

  public void setMerchantTradingOffers(MerchantOffers merchantTradingOffers) {
    this.merchantTradingOffers = merchantTradingOffers;
  }

  public FakePlayer getFakePlayer(ServerLevel level, BlockPos blockPos) {
    if (FakePlayer.isInvalidFakePlayer(this.fakePlayer)) {
      this.fakePlayer = new FakePlayer(level, blockPos);
      return this.fakePlayer;
    }

    return this.fakePlayer.updatePosition(level, blockPos);
  }

  public NavigationType getAppliedNavigationType() {
    return this.appliedNavigationType;
  }

  public void setAppliedNavigationType(NavigationType appliedNavigationType) {
    this.appliedNavigationType = appliedNavigationType;
  }

  public int getNPCDataVersion() {
    return this.npcDataVersion;
  }

  public void setNPCDataVersion(int npcDataVersion) {
    this.npcDataVersion = npcDataVersion;
  }
}
