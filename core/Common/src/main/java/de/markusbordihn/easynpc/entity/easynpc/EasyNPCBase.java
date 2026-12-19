/*
 * Copyright 2023 Markus Bordihn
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

import de.markusbordihn.easynpc.data.action.UniqueActionIdAssigner;
import de.markusbordihn.easynpc.data.attribute.NavigationType;
import de.markusbordihn.easynpc.data.server.ServerEntityData;
import de.markusbordihn.easynpc.data.status.StatusDataType;
import de.markusbordihn.easynpc.data.synched.SynchedDataIndex;
import de.markusbordihn.easynpc.data.ticker.TickerType;
import de.markusbordihn.easynpc.entity.easynpc.data.ActionEventDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.AddonDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.AttackDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.AttributeDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ConfigDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ConfigurationDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.DialogDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.DisplayAttributeDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.FactionDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.InventoryDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ModelDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.NavigationDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ObjectiveDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.OwnerDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.PresetDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ProfessionDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ProgressionDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.RenderDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ServerDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.SkinDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.SoundDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.StateDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.StatusDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.TickerDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.TradingDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.VariantDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.handlers.ActionHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.AttributeHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.BaseTickHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.PendingActionHandler;
import de.markusbordihn.easynpc.server.player.FakePlayer;
import java.util.EnumMap;
import java.util.Map;
import java.util.function.BiConsumer;
import java.util.function.Consumer;
import net.minecraft.core.BlockPos;
import net.minecraft.core.HolderLookup;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.network.syncher.SynchedEntityData;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.Saddleable;
import net.minecraft.world.entity.SpawnGroupData;
import net.minecraft.world.item.trading.MerchantOffers;

public interface EasyNPCBase<E extends Mob>
    extends Saddleable,
        EasyNPC<E>,
        ActionEventDataCapable<E>,
        AddonDataCapable<E>,
        ActionHandler<E>,
        AttackDataCapable<E>,
        AttributeDataCapable<E>,
        AttributeHandler<E>,
        BaseTickHandler<E>,
        ConfigDataCapable<E>,
        ConfigurationDataCapable<E>,
        DialogDataCapable<E>,
        DisplayAttributeDataCapable<E>,
        FactionDataCapable<E>,
        InventoryDataCapable<E>,
        ModelDataCapable<E>,
        NavigationDataCapable<E>,
        ObjectiveDataCapable<E>,
        OwnerDataCapable<E>,
        PendingActionHandler<E>,
        PresetDataCapable<E>,
        ProfessionDataCapable<E>,
        ProgressionDataCapable<E>,
        RenderDataCapable<E>,
        ServerDataCapable<E>,
        SkinDataCapable<E>,
        SoundDataCapable<E>,
        StateDataCapable<E>,
        StatusDataCapable<E>,
        TickerDataCapable<E>,
        TradingDataCapable<E>,
        VariantDataCapable<E> {

  EasyNPCRuntimeState getEasyNPCRuntimeState();

  @Override
  default int getTicker(TickerType tickerType) {
    return this.getEasyNPCRuntimeState().getTickers().getOrDefault(tickerType, 0);
  }

  @Override
  default void setTicker(TickerType tickerType, int ticker) {
    this.getEasyNPCRuntimeState().getTickers().put(tickerType, ticker);
  }

  @Override
  default int getCustomTicker(ResourceLocation tickerId) {
    return this.getEasyNPCRuntimeState().getCustomTickers().getOrDefault(tickerId, 0);
  }

  @Override
  default void setCustomTicker(ResourceLocation tickerId, int ticker) {
    this.getEasyNPCRuntimeState().getCustomTickers().put(tickerId, ticker);
  }

  @Override
  default EnumMap<StatusDataType, Boolean> getStatusDataFlags() {
    return this.getEasyNPCRuntimeState().getStatusDataFlags();
  }

  @Override
  default EnumMap<StatusDataType, Long> getStatusDataTimestamps() {
    return this.getEasyNPCRuntimeState().getStatusDataTimestamps();
  }

  @Override
  default SimpleContainer getEasyNPCInventory() {
    return this.getEasyNPCRuntimeState().getInventory();
  }

  @Override
  default CompoundTag getAddonDataTag() {
    return this.getEasyNPCRuntimeState().getAddonDataTag();
  }

  @Override
  default void setAddonDataTag(CompoundTag addonDataTag) {
    this.getEasyNPCRuntimeState().setAddonDataTag(addonDataTag);
  }

  @Override
  default CompoundTag getAddonInventoryTag() {
    return this.getEasyNPCRuntimeState().getAddonInventoryTag();
  }

  @Override
  default void setAddonInventoryTag(CompoundTag addonInventoryTag) {
    this.getEasyNPCRuntimeState().setAddonInventoryTag(addonInventoryTag);
  }

  @Override
  default Map<ResourceLocation, SimpleContainer> getAddonInventories() {
    return this.getEasyNPCRuntimeState().getAddonInventories();
  }

  @Override
  default MerchantOffers getMerchantTradingOffers() {
    return this.getEasyNPCRuntimeState().getMerchantTradingOffers();
  }

  @Override
  default void setMerchantTradingOffers(MerchantOffers merchantOffers) {
    this.getEasyNPCRuntimeState().setMerchantTradingOffers(merchantOffers);
  }

  @Override
  default int getNPCDataVersion() {
    return this.getEasyNPCRuntimeState().getNPCDataVersion();
  }

  @Override
  default void setNPCDataVersion(int version) {
    this.getEasyNPCRuntimeState().setNPCDataVersion(version);
  }

  @Override
  default FakePlayer getFakePlayer(ServerLevel level, BlockPos blockPos) {
    return this.getEasyNPCRuntimeState().getFakePlayer(level, blockPos);
  }

  @Override
  default NavigationType getAppliedNavigationType() {
    return this.getEasyNPCRuntimeState().getAppliedNavigationType();
  }

  @Override
  default <T> void defineSynchedEntityData(
      SynchedEntityData.Builder builder, SynchedDataIndex synchedDataIndex, T defaultData) {
    this.getEasyNPCRuntimeState()
        .getSynchedEntityData()
        .define(builder, synchedDataIndex, defaultData);
  }

  @Override
  default <T> void setSynchedEntityData(
      SynchedDataIndex synchedDataIndex, T data, boolean forceUpdate) {
    if (synchedDataIndex.persistent) {
      this.markNPCDataUpdated(synchedDataIndex);
    }
    this.getEasyNPCRuntimeState().getSynchedEntityData().set(synchedDataIndex, data, forceUpdate);
  }

  @Override
  default <T> T getSynchedEntityData(SynchedDataIndex synchedDataIndex) {
    return this.getEasyNPCRuntimeState().getSynchedEntityData().get(synchedDataIndex);
  }

  @Override
  default void defineServerEntityData() {
    this.getEasyNPCRuntimeState().setServerEntityData(new ServerEntityData(this.getEntity()));
  }

  @Override
  default ServerEntityData getServerEntityData() {
    if (this.getEasyNPCRuntimeState().getServerEntityData() == null) {
      this.defineServerEntityData();
    }
    return this.getEasyNPCRuntimeState().getServerEntityData();
  }

  default void registerEasyNPCDefaultVariant(Enum<?> variant) {
    log.debug("Register default variant for {} with variant {} ...", this, variant);
    VariantDataCapable<E> variantData = this.getEasyNPCVariantData();
    if (variantData != null) {
      if (variantData.getSkinVariantType() == variant) {
        variantData.handleSkinVariantTypeChange(variant);
      } else {
        variantData.setSkinVariantType(variant);
      }
    }
    SoundDataCapable<E> soundData = this.getEasyNPCSoundData();
    if (soundData != null) {
      soundData.registerDefaultSoundData(variant);
    }
  }

  default SpawnGroupData getVanillaSpawnGroupData(SpawnGroupData spawnGroupData) {
    return spawnGroupData;
  }

  default SpawnGroupData finalizeEasyNPCSpawn(SpawnGroupData spawnGroupData) {
    log.debug("Finalize spawn for {} ...", this);

    NavigationDataCapable<?> navigationData = this.getEasyNPCNavigationData();
    if (navigationData != null) {
      navigationData.setHomePositionIfMissing(this.getEntity().blockPosition());
    }

    StatusDataCapable<?> statusData = this.getEasyNPCStatusData();
    if (statusData == null || !statusData.getStatusDataFlag(StatusDataType.FINALIZED)) {
      this.registerEasyNPCDefaultData();
    } else {
      log.debug("Skip default data registration for {} ...", this);
    }

    return spawnGroupData;
  }

  default void defineEasyNPCBaseSyncedData(SynchedEntityData.Builder builder) {
    // First define variant data to ensure that all other data can be linked to the variant.
    this.ifPresent(
        this.getEasyNPCVariantData(), VariantDataCapable::defineSynchedVariantData, builder);

    this.ifPresent(
        this.getEasyNPCActionEventData(), ActionEventDataCapable::defineSynchedActionData, builder);
    this.ifPresent(
        this.getEasyNPCAttackData(), AttackDataCapable::defineSynchedAttackData, builder);
    this.ifPresent(
        this.getEasyNPCAttributeData(), AttributeDataCapable::defineSynchedAttributeData, builder);
    this.ifPresent(
        this.getEasyNPCDialogData(), DialogDataCapable::defineSynchedDialogData, builder);
    DisplayAttributeDataCapable<E> displayAttributeData = this.getEasyNPCDisplayAttributeData();
    if (displayAttributeData != null) {
      displayAttributeData.defineSynchedDisplayAttributeData(builder);
      displayAttributeData.defineSynchedVisibilityConditionData(builder);
    }
    this.ifPresent(this.getEasyNPCModelData(), ModelDataCapable::defineSynchedModelData, builder);
    this.ifPresent(
        this.getEasyNPCNavigationData(),
        NavigationDataCapable::defineSynchedNavigationData,
        builder);
    this.ifPresent(this.getEasyNPCOwnerData(), OwnerDataCapable::defineSynchedOwnerData, builder);
    this.ifPresent(
        this.getEasyNPCProfessionData(),
        ProfessionDataCapable::defineSynchedProfessionData,
        builder);
    this.ifPresent(
        this.getEasyNPCProgressionData(),
        ProgressionDataCapable::defineSynchedProgressionData,
        builder);
    this.ifPresent(
        this.getEasyNPCRenderData(), RenderDataCapable::defineSynchedRenderData, builder);
    this.ifPresent(this.getEasyNPCSkinData(), SkinDataCapable::defineSynchedSkinData, builder);
    this.ifPresent(this.getEasyNPCSoundData(), SoundDataCapable::defineSynchedSoundData, builder);
    this.ifPresent(
        this.getEasyNPCStatusData(), StatusDataCapable::defineSynchedStatusData, builder);
    this.ifPresent(
        this.getEasyNPCTradingData(), TradingDataCapable::defineSynchedTradingData, builder);
  }

  default void defineEasyNPCBaseServerSideData() {
    if (!this.isServerSideInstance()) {
      return;
    }

    ServerDataCapable<E> serverData = this.getEasyNPCServerData();
    if (serverData == null) {
      log.error("No server data available for {}", this.getEntityUUID());
      return;
    }

    if (!serverData.hasServerEntityData()) {
      serverData.defineServerEntityData();
    }

    this.ifPresent(
        this.getEasyNPCActionEventData(), ActionEventDataCapable::defineCustomActionData);
    this.ifPresent(this.getEasyNPCAttackData(), AttackDataCapable::defineCustomAttackData);
    this.ifPresent(this.getEasyNPCDialogData(), DialogDataCapable::defineCustomDialogData);
    this.ifPresent(
        this.getEasyNPCDisplayAttributeData(),
        DisplayAttributeDataCapable::defineCustomVisibilityConditionData);
    this.ifPresent(this.getEasyNPCObjectiveData(), ObjectiveDataCapable::defineCustomObjectiveData);
    this.ifPresent(this.getEasyNPCStateData(), StateDataCapable::defineCustomStateData);
    this.ifPresent(this.getEasyNPCPresetData(), PresetDataCapable::defineCustomPresetData);
    this.ifPresent(this.getEasyNPCFactionData(), FactionDataCapable::defineCustomFactionData);
  }

  default void handleEasyNPCData(String dataName, Runnable dataOperation) {
    try {
      dataOperation.run();
    } catch (Exception exception) {
      log.error(
          "Failed to handle {} data for {} ({}), using defaults instead!",
          dataName,
          this,
          this.getEntityUUID(),
          exception);
    }
  }

  default void addEasyNPCBaseAdditionalSaveData(
      CompoundTag compoundTag, HolderLookup.Provider provider) {
    this.handleEasyNPCData(
        "action event",
        this.getEasyNPCActionEventData(),
        ActionEventDataCapable::addAdditionalActionData,
        compoundTag);
    this.handleEasyNPCData(
        "attack",
        this.getEasyNPCAttackData(),
        AttackDataCapable::addAdditionalAttackData,
        compoundTag);
    this.handleEasyNPCData(
        "attribute",
        this.getEasyNPCAttributeData(),
        AttributeDataCapable::addAdditionalAttributeData,
        compoundTag);
    this.handleEasyNPCData(
        "config",
        this.getEasyNPCConfigData(),
        ConfigDataCapable::addAdditionalConfigData,
        compoundTag);
    this.handleEasyNPCData(
        "dialog",
        this.getEasyNPCDialogData(),
        DialogDataCapable::addAdditionalDialogData,
        compoundTag);
    this.handleEasyNPCData(
        "display attribute",
        this.getEasyNPCDisplayAttributeData(),
        DisplayAttributeDataCapable::addAdditionalDisplayAttributeData,
        compoundTag);
    this.handleEasyNPCData(
        "faction",
        this.getEasyNPCFactionData(),
        FactionDataCapable::addAdditionalFactionData,
        compoundTag);
    this.handleEasyNPCData(
        "inventory",
        this.getEasyNPCInventoryData(),
        inventoryData -> inventoryData.addAdditionalInventoryData(compoundTag, provider));
    this.handleEasyNPCData(
        "addon",
        this.getEasyNPCAddonData(),
        addonData -> addonData.addAdditionalAddonData(compoundTag, provider));
    this.handleEasyNPCData(
        "model", this.getEasyNPCModelData(), ModelDataCapable::addAdditionalModelData, compoundTag);
    this.handleEasyNPCData(
        "navigation",
        this.getEasyNPCNavigationData(),
        NavigationDataCapable::addAdditionalNavigationData,
        compoundTag);
    this.handleEasyNPCData(
        "objective",
        this.getEasyNPCObjectiveData(),
        ObjectiveDataCapable::addAdditionalObjectiveData,
        compoundTag);
    this.handleEasyNPCData(
        "owner", this.getEasyNPCOwnerData(), OwnerDataCapable::addAdditionalOwnerData, compoundTag);
    this.handleEasyNPCData(
        "preset",
        this.getEasyNPCPresetData(),
        PresetDataCapable::addAdditionalPresetData,
        compoundTag);
    this.handleEasyNPCData(
        "profession",
        this.getEasyNPCProfessionData(),
        ProfessionDataCapable::addAdditionalProfessionData,
        compoundTag);
    this.handleEasyNPCData(
        "progression",
        this.getEasyNPCProgressionData(),
        ProgressionDataCapable::addAdditionalProgressionData,
        compoundTag);
    this.handleEasyNPCData(
        "render",
        this.getEasyNPCRenderData(),
        RenderDataCapable::addAdditionalRenderData,
        compoundTag);
    this.handleEasyNPCData(
        "skin", this.getEasyNPCSkinData(), SkinDataCapable::addAdditionalSkinData, compoundTag);
    this.handleEasyNPCData(
        "sound", this.getEasyNPCSoundData(), SoundDataCapable::addAdditionalSoundData, compoundTag);
    this.handleEasyNPCData(
        "state", this.getEasyNPCStateData(), StateDataCapable::addAdditionalStateData, compoundTag);
    this.handleEasyNPCData(
        "status",
        this.getEasyNPCStatusData(),
        StatusDataCapable::addAdditionalStatusData,
        compoundTag);
    this.handleEasyNPCData(
        "trading",
        this.getEasyNPCTradingData(),
        tradingData -> tradingData.addAdditionalTradingData(compoundTag, provider));
    this.handleEasyNPCData(
        "variant",
        this.getEasyNPCVariantData(),
        VariantDataCapable::addAdditionalVariantData,
        compoundTag);
  }

  default void readEasyNPCBaseAdditionalSaveData(
      CompoundTag compoundTag, HolderLookup.Provider provider) {
    // First read important data to ensure that all other data can be linked to the variant.
    this.handleEasyNPCData(
        "config",
        this.getEasyNPCConfigData(),
        ConfigDataCapable::readAdditionalConfigData,
        compoundTag);
    this.handleEasyNPCData(
        "variant",
        this.getEasyNPCVariantData(),
        VariantDataCapable::readAdditionalVariantData,
        compoundTag);

    ActionEventDataCapable<E> actionEventData = this.getEasyNPCActionEventData();
    this.handleEasyNPCData(
        "action event",
        actionEventData,
        ActionEventDataCapable::readAdditionalActionData,
        compoundTag);
    this.handleEasyNPCData(
        "attack",
        this.getEasyNPCAttackData(),
        AttackDataCapable::readAdditionalAttackData,
        compoundTag);
    this.handleEasyNPCData(
        "attribute",
        this.getEasyNPCAttributeData(),
        AttributeDataCapable::readAdditionalAttributeData,
        compoundTag);
    DialogDataCapable<E> dialogData = this.getEasyNPCDialogData();
    this.handleEasyNPCData(
        "dialog", dialogData, DialogDataCapable::readAdditionalDialogData, compoundTag);
    this.handleEasyNPCData(
        "display attribute",
        this.getEasyNPCDisplayAttributeData(),
        DisplayAttributeDataCapable::readAdditionalDisplayAttributeData,
        compoundTag);
    this.handleEasyNPCData(
        "faction",
        this.getEasyNPCFactionData(),
        FactionDataCapable::readAdditionalFactionData,
        compoundTag);
    this.handleEasyNPCData(
        "inventory",
        this.getEasyNPCInventoryData(),
        inventoryData -> inventoryData.readAdditionalInventoryData(compoundTag, provider));
    this.handleEasyNPCData(
        "addon",
        this.getEasyNPCAddonData(),
        addonData -> addonData.readAdditionalAddonData(compoundTag, provider));
    this.handleEasyNPCData(
        "model",
        this.getEasyNPCModelData(),
        ModelDataCapable::readAdditionalModelData,
        compoundTag);
    NavigationDataCapable<E> navigationData = this.getEasyNPCNavigationData();
    this.handleEasyNPCData(
        "navigation",
        navigationData,
        NavigationDataCapable::readAdditionalNavigationData,
        compoundTag);
    this.handleEasyNPCData(
        "owner",
        this.getEasyNPCOwnerData(),
        OwnerDataCapable::readAdditionalOwnerData,
        compoundTag);
    this.handleEasyNPCData(
        "preset",
        this.getEasyNPCPresetData(),
        PresetDataCapable::readAdditionalPresetData,
        compoundTag);
    this.handleEasyNPCData(
        "profession",
        this.getEasyNPCProfessionData(),
        ProfessionDataCapable::readAdditionalProfessionData,
        compoundTag);
    this.handleEasyNPCData(
        "progression",
        this.getEasyNPCProgressionData(),
        ProgressionDataCapable::readAdditionalProgressionData,
        compoundTag);
    this.handleEasyNPCData(
        "render",
        this.getEasyNPCRenderData(),
        RenderDataCapable::readAdditionalRenderData,
        compoundTag);
    this.handleEasyNPCData(
        "skin", this.getEasyNPCSkinData(), SkinDataCapable::readAdditionalSkinData, compoundTag);
    this.handleEasyNPCData(
        "sound",
        this.getEasyNPCSoundData(),
        SoundDataCapable::readAdditionalSoundData,
        compoundTag);
    this.handleEasyNPCData(
        "state",
        this.getEasyNPCStateData(),
        StateDataCapable::readAdditionalStateData,
        compoundTag);
    StatusDataCapable<E> statusData = this.getEasyNPCStatusData();
    this.handleEasyNPCData(
        "status", statusData, StatusDataCapable::readAdditionalStatusData, compoundTag);
    TradingDataCapable<E> tradingData = this.getEasyNPCTradingData();
    this.handleEasyNPCData(
        "trading",
        tradingData,
        tradingDataCapable -> tradingDataCapable.readAdditionalTradingData(compoundTag, provider));
    this.handleEasyNPCData(
        "action ids",
        () ->
            UniqueActionIdAssigner.assign(
                dialogData != null ? dialogData.getDialogDataSet() : null,
                actionEventData != null ? actionEventData.getActionEventSet() : null,
                tradingData != null ? tradingData.getTradingDataSet() : null));

    this.handleEasyNPCData(
        "objective",
        this.getEasyNPCObjectiveData(),
        ObjectiveDataCapable::readAdditionalObjectiveData,
        compoundTag);

    this.handleEasyNPCData(
        "navigation refresh", navigationData, NavigationDataCapable::refreshNavigation);

    if (statusData != null) {
      boolean replacesRunningNPCData = this.isAddedToServerLevel();
      this.handleEasyNPCData(
          "status tracking",
          () -> statusData.trackLoadedNPCData(compoundTag, replacesRunningNPCData));
    }

    this.getMob().setPersistenceRequired();
  }

  private <D> void ifPresent(D data, Consumer<D> dataOperation) {
    if (data != null) {
      dataOperation.accept(data);
    }
  }

  private <D, A> void ifPresent(D data, BiConsumer<D, A> dataOperation, A argument) {
    if (data != null) {
      dataOperation.accept(data, argument);
    }
  }

  private <D> void handleEasyNPCData(String dataName, D data, Consumer<D> dataOperation) {
    if (data != null) {
      this.handleEasyNPCData(dataName, () -> dataOperation.accept(data));
    }
  }

  private <D> void handleEasyNPCData(
      String dataName, D data, BiConsumer<D, CompoundTag> dataOperation, CompoundTag compoundTag) {
    if (data != null) {
      this.handleEasyNPCData(dataName, () -> dataOperation.accept(data, compoundTag));
    }
  }

  private boolean isAddedToServerLevel() {
    Entity entity = this.getEntity();
    return entity.level() instanceof ServerLevel serverLevel
        && serverLevel.getEntity(entity.getId()) == entity;
  }
}
