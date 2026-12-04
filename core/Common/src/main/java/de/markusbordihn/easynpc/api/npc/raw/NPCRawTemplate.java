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

package de.markusbordihn.easynpc.api.npc.raw;

import static java.util.Objects.hash;

import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.api.npc.BaseEasyNPC;
import de.markusbordihn.easynpc.data.attribute.NavigationType;
import de.markusbordihn.easynpc.data.configuration.ConfigurationData;
import de.markusbordihn.easynpc.data.model.ModelType;
import de.markusbordihn.easynpc.data.npc.NPCType;
import de.markusbordihn.easynpc.data.npc.RawNPCType;
import de.markusbordihn.easynpc.data.server.ServerEntityData;
import de.markusbordihn.easynpc.data.skin.SkinModel;
import de.markusbordihn.easynpc.data.skin.variant.ZombieSkinVariant;
import de.markusbordihn.easynpc.data.sound.SoundType;
import de.markusbordihn.easynpc.data.status.StatusDataType;
import de.markusbordihn.easynpc.data.synched.SynchedDataIndex;
import de.markusbordihn.easynpc.data.synched.SynchedEntityData;
import de.markusbordihn.easynpc.data.ticker.TickerType;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPCBase;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.EasyNPCBodyRotationControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.EasyNPCFlyingMoveControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.EasyNPCLookControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.EasyNPCSwimmingLookControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.EasyNPCSwimmingMoveControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.navigation.EasyNPCWaterBoundPathNavigation;
import de.markusbordihn.easynpc.entity.easynpc.handlers.AttackHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.BossBarHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.InteractionHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.SpawnRandomnessHandler;
import de.markusbordihn.easynpc.entity.easynpc.handlers.VisibilityHandler;
import de.markusbordihn.easynpc.handler.AttributeHandler;
import de.markusbordihn.easynpc.handler.VisibilityConditionTracker;
import de.markusbordihn.easynpc.network.syncher.EntityDataSerializersManager;
import de.markusbordihn.easynpc.server.player.FakePlayer;
import de.markusbordihn.easynpc.utils.TextUtils;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import net.minecraft.core.BlockPos;
import net.minecraft.core.component.DataComponents;
import net.minecraft.network.chat.Component;
import net.minecraft.network.protocol.game.ClientboundAddEntityPacket;
import net.minecraft.network.syncher.EntityDataAccessor;
import net.minecraft.network.syncher.EntityDataSerializers;
import net.minecraft.network.syncher.SynchedEntityData.Builder;
import net.minecraft.resources.Identifier;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.sounds.SoundEvent;
import net.minecraft.sounds.SoundEvents;
import net.minecraft.util.RandomSource;
import net.minecraft.util.TimeUtil;
import net.minecraft.util.valueproviders.UniformInt;
import net.minecraft.world.DifficultyInstance;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.damagesource.DamageSource;
import net.minecraft.world.entity.ConversionParams;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.EntityDimensions;
import net.minecraft.world.entity.EntityReference;
import net.minecraft.world.entity.EntitySpawnReason;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.entity.EquipmentSlot;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.Pose;
import net.minecraft.world.entity.SpawnGroupData;
import net.minecraft.world.entity.ai.control.BodyRotationControl;
import net.minecraft.world.entity.ai.control.LookControl;
import net.minecraft.world.entity.ai.control.MoveControl;
import net.minecraft.world.entity.ai.goal.GoalSelector;
import net.minecraft.world.entity.ai.navigation.FlyingPathNavigation;
import net.minecraft.world.entity.ai.navigation.PathNavigation;
import net.minecraft.world.entity.item.ItemEntity;
import net.minecraft.world.entity.monster.zombie.Zombie;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.ItemUseAnimation;
import net.minecraft.world.item.component.Consumable;
import net.minecraft.world.item.trading.MerchantOffer;
import net.minecraft.world.item.trading.MerchantOffers;
import net.minecraft.world.level.Explosion;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.ServerLevelAccessor;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.pathfinder.PathType;
import net.minecraft.world.level.portal.TeleportTransition;
import net.minecraft.world.level.storage.ValueInput;
import net.minecraft.world.level.storage.ValueOutput;
import net.minecraft.world.phys.Vec3;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

// TEMPLATE_INSERT:IMPORTS

/*
 * ⚠️ WARNING: This file is auto-generated. DO NOT EDIT THIS FILE DIRECTLY!
 *
 * Any manual changes will be overwritten during the next build.
 * To add custom logic or methods to this class, please use a corresponding `.methods` file.
 *
 * This class is generated by the `generateRawNPCs` Gradle task.
 */
public class NPCRawTemplate extends Zombie
    implements EasyNPCBase<Zombie>, Consumable.OverrideConsumeSound {

  public static final RawNPCType NPC_TYPE = RawNPCType.ZOMBIE;
  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  protected static final EnumMap<SynchedDataIndex, EntityDataAccessor<?>> entityDataAccessorMap =
      new EnumMap<>(SynchedDataIndex.class);
  private static final UniformInt PERSISTENT_ANGER_TIME = TimeUtil.rangeOfSeconds(20, 39);

  static {
    entityDataAccessorMap.put(
        SynchedDataIndex.ACTION_HAS_INTERACTION_EVENT,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.BOOLEAN));

    entityDataAccessorMap.put(
        SynchedDataIndex.ATTACK_IS_CHARGING_CROSSBOW,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.BOOLEAN));

    entityDataAccessorMap.put(
        SynchedDataIndex.ENTITY_ATTRIBUTES,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.ENTITY_ATTRIBUTES));

    entityDataAccessorMap.put(
        SynchedDataIndex.DISPLAY_ATTRIBUTE_SET,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.DISPLAY_ATTRIBUTE));
    entityDataAccessorMap.put(
        SynchedDataIndex.DISPLAY_HAS_VISIBILITY_CONDITIONS,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.BOOLEAN));

    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_POSE,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MODEL_POSE));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_POSE_NAME,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.STRING));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_ANIMATION,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MODEL_ANIMATION_DATA));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_ROOT_DATA,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.ROOT_MODEL_DATA));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_POSITION,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MODEL_PART_POSITION));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_ROTATION,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MODEL_PART_ROTATION));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_SCALE,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MODEL_PART_SCALE));
    entityDataAccessorMap.put(
        SynchedDataIndex.MODEL_VISIBILITY,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MODEL_PART_VISIBILITY));

    entityDataAccessorMap.put(
        SynchedDataIndex.NAVIGATION_HOME_POSITION,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.BLOCK_POS));

    entityDataAccessorMap.put(
        SynchedDataIndex.OWNER_REFERENCE,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.OPTIONAL_LIVING_ENTITY_REFERENCE));

    entityDataAccessorMap.put(
        SynchedDataIndex.PAUSED,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.BOOLEAN));

    entityDataAccessorMap.put(
        SynchedDataIndex.PROFESSION,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.PROFESSION));

    entityDataAccessorMap.put(
        SynchedDataIndex.PROGRESSION,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.PROGRESSION));

    entityDataAccessorMap.put(
        SynchedDataIndex.RENDER_DATA,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.RENDER_DATA_ENTRY));

    entityDataAccessorMap.put(
        SynchedDataIndex.SKIN_DATA,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.SKIN_DATA_ENTRY));

    entityDataAccessorMap.put(
        SynchedDataIndex.SOUND_DATA_SET,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.SOUND_DATA_SET));

    entityDataAccessorMap.put(
        SynchedDataIndex.TRADING_DATA_SET,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.TRADING_DATA_SET));
    entityDataAccessorMap.put(
        SynchedDataIndex.TRADING_INVENTORY,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.COMPOUND_TAG));
    entityDataAccessorMap.put(
        SynchedDataIndex.TRADING_MERCHANT_OFFERS,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializersManager.MERCHANT_OFFERS));

    entityDataAccessorMap.put(
        SynchedDataIndex.VARIANT_TYPE,
        net.minecraft.network.syncher.SynchedEntityData.defineId(
            NPCRawTemplate.class, EntityDataSerializers.STRING));
  }

  private final EnumMap<TickerType, Integer> tickerMap = new EnumMap<>(TickerType.class);
  private final Map<Identifier, Integer> customTickerMap = new HashMap<>();
  private final EnumMap<StatusDataType, Boolean> statusDataFlagMap =
      new EnumMap<>(StatusDataType.class);
  private final EnumMap<StatusDataType, Long> statusDataTimestampMap =
      new EnumMap<>(StatusDataType.class);
  private final BossBarHandler bossBarHandler = new BossBarHandler();
  private final SimpleContainer easyNPCInventory =
      new SimpleContainer(INVENTORY_SIZE) {
        @Override
        public void setChanged() {
          super.setChanged();
          NPCRawTemplate.this.markNPCDataUpdated("inventory");
        }
      };
  protected MerchantOffers merchantTradingOffers;
  private ServerEntityData serverEntityData;
  private int attackAnimationTick;
  private int npcDataVersion = -1;
  private long persistentAngerEndTime;
  private EntityReference<LivingEntity> persistentAngerTarget;
  private SynchedEntityData synchedEntityData;
  private Player tradingPlayer;
  private FakePlayer fakePlayer;
  private NavigationType appliedNavigationType;
  private MoveControl defaultMoveControl;
  private LookControl defaultLookControl;

  public NPCRawTemplate(EntityType<? extends Zombie> entityType, Level level, Enum<?> variant) {
    this(entityType, level);
    this.registerEasyNPCDefaultVariant(variant);
  }

  public NPCRawTemplate(EntityType<? extends Zombie> entityType, Level level) {
    super(entityType, level);
    this.lookControl = new EasyNPCLookControl(this);
    // Minecraft 26.2 Mob#<init> resets Mob#persistenceRequired after defineSynchedData, see #862.
    this.setPersistenceRequired();
  }

  @Override
  public NPCType getNPCType() {
    return NPC_TYPE;
  }

  @Override
  public FakePlayer getFakePlayer(ServerLevel level, BlockPos blockPos) {
    if (FakePlayer.isInvalidFakePlayer(this.fakePlayer)) {
      this.fakePlayer = new FakePlayer(level, blockPos);
      return this.fakePlayer;
    }

    return this.fakePlayer.updatePosition(level, blockPos);
  }

  @Override
  public int getTicker(TickerType tickerType) {
    return this.tickerMap.getOrDefault(tickerType, 0);
  }

  @Override
  public void setTicker(TickerType tickerType, int ticker) {
    this.tickerMap.put(tickerType, ticker);
  }

  @Override
  public int getCustomTicker(Identifier tickerId) {
    return this.customTickerMap.getOrDefault(tickerId, 0);
  }

  @Override
  public void setCustomTicker(Identifier tickerId, int ticker) {
    this.customTickerMap.put(tickerId, ticker);
  }

  @Override
  public EnumMap<StatusDataType, Boolean> getStatusDataFlags() {
    return this.statusDataFlagMap;
  }

  @Override
  public EnumMap<StatusDataType, Long> getStatusDataTimestamps() {
    return this.statusDataTimestampMap;
  }

  @Override
  public void onCrossbowAttackPerformed() {
    this.noActionTime = 0;
  }

  @Override
  public int getAttackAnimationTick() {
    return this.attackAnimationTick;
  }

  @Override
  public boolean doHurtTarget(ServerLevel serverLevel, Entity entity) {
    this.attackAnimationTick = 10;
    this.level().broadcastEntityEvent(this, (byte) 4);
    return super.doHurtTarget(serverLevel, entity);
  }

  @Override
  public void handleEntityEvent(byte flag) {
    super.handleEntityEvent(flag);
    if (flag == 4) {
      this.attackAnimationTick = 10;
    }
  }

  @Override
  public void aiStep() {
    super.aiStep();

    if (this.isClientSideInstance()) {
      this.updateSwingTime();
      if (this.attackAnimationTick > 0) {
        --this.attackAnimationTick;
      }
    } else {
      this.updatePersistentAnger((ServerLevel) this.level(), true);
      this.handleWaterEscapeTick();
      this.handleBlockedVehicleMountingTick();
      this.bossBarHandler.tick(this);
    }
  }

  @Override
  public Component getName() {
    Component component = this.getCustomName();
    return component != null ? TextUtils.removeAction(component) : this.getTypeName();
  }

  @Override
  public boolean hurtServer(ServerLevel serverLevel, DamageSource damageSource, float damage) {
    this.handleHurtEvent(damageSource, damage);
    return super.hurtServer(serverLevel, damageSource, damage);
  }

  @Override
  public void die(DamageSource damageSource) {
    this.handleDieEvent(damageSource);
    this.bossBarHandler.removeAllPlayers();
    super.die(damageSource);
  }

  @Override
  protected void dropEquipment(ServerLevel serverLevel) {
    super.dropEquipment(serverLevel);
    this.dropInventoryOnDeath(serverLevel);
  }

  @Override
  public SimpleContainer getEasyNPCInventory() {
    return this.easyNPCInventory;
  }

  @Override
  public boolean canPickUpLoot() {
    return this.canPickUpItemsIntoInventory();
  }

  @Override
  public boolean wantsToPickUp(ServerLevel serverLevel, ItemStack itemStack) {
    if (this.canPickUpItemsIntoInventory()) {
      return this.easyNPCInventory.canAddItem(itemStack);
    }

    return super.wantsToPickUp(serverLevel, itemStack);
  }

  @Override
  protected void pickUpItem(ServerLevel serverLevel, ItemEntity itemEntity) {
    if (!this.canPickUpItemsIntoInventory()) {
      super.pickUpItem(serverLevel, itemEntity);
      return;
    }

    ItemStack itemStack = itemEntity.getItem();
    if (!this.easyNPCInventory.canAddItem(itemStack)) {
      return;
    }

    this.onItemPickup(itemEntity);
    int pickedUpCount = itemStack.getCount();
    ItemStack remainingItemStack = this.easyNPCInventory.addItem(itemStack);
    this.take(itemEntity, pickedUpCount - remainingItemStack.getCount());
    if (remainingItemStack.isEmpty()) {
      itemEntity.discard();
    } else {
      itemStack.setCount(remainingItemStack.getCount());
    }
  }

  @Override
  public void setItemSlot(EquipmentSlot equipmentSlot, ItemStack itemStack) {
    boolean isChanged = !ItemStack.matches(this.getItemBySlot(equipmentSlot), itemStack);
    super.setItemSlot(equipmentSlot, itemStack);
    if (isChanged && !this.level().isClientSide()) {
      this.markNPCDataUpdated("equipment " + equipmentSlot.getName());
    }
  }

  @Override
  public void setCustomName(Component customName) {
    boolean isChanged = !Objects.equals(this.getCustomName(), customName);
    super.setCustomName(customName);
    if (isChanged && !this.level().isClientSide()) {
      this.markNPCDataUpdated("custom name");
    }
  }

  @Override
  public void remove(RemovalReason removalReason) {
    this.bossBarHandler.removeAllPlayers();
    VisibilityConditionTracker.removeNPC(this);
    super.remove(removalReason);
  }

  @Override
  public void startSeenByPlayer(ServerPlayer serverPlayer) {
    super.startSeenByPlayer(serverPlayer);
    VisibilityConditionTracker.startSeenByPlayer(this, serverPlayer);
    this.bossBarHandler.startSeenByPlayer(serverPlayer);
  }

  @Override
  public void stopSeenByPlayer(ServerPlayer serverPlayer) {
    super.stopSeenByPlayer(serverPlayer);
    VisibilityConditionTracker.stopSeenByPlayer(this, serverPlayer);
    this.bossBarHandler.stopSeenByPlayer(serverPlayer);
  }

  @Override
  public void kill(ServerLevel serverLevel) {
    this.handleKillEvent();
    super.kill(serverLevel);
  }

  @Override
  public Entity teleport(TeleportTransition teleportTransition) {
    this.handleChangeDimensionEvent(teleportTransition);
    return super.teleport(teleportTransition);
  }

  @Override
  public InteractionResult mobInteract(Player player, InteractionHand hand) {
    return InteractionHandler.handleMobInteraction(this, player, hand);
  }

  @Override
  public boolean isClientSide() {
    return this.isClientSideInstance();
  }

  @Override
  public boolean isInvisible() {
    return VisibilityHandler.handleIsInvisible(this, super.isInvisible());
  }

  @Override
  public boolean isInvisibleTo(Player player) {
    return VisibilityHandler.handleIsInvisibleToPlayer(this, player, super.isInvisibleTo(player));
  }

  @Override
  public Player getTradingPlayer() {
    return this.tradingPlayer;
  }

  @Override
  public void setTradingPlayer(Player player) {
    this.tradingPlayer = player;
  }

  @Override
  public MerchantOffers getMerchantTradingOffers() {
    return this.merchantTradingOffers;
  }

  @Override
  public void setMerchantTradingOffers(MerchantOffers merchantOffers) {
    this.merchantTradingOffers = merchantOffers;
  }

  @Override
  public void rewardTradeXp(MerchantOffer merchantOffer) {
    this.rewardMerchantTradeXp(merchantOffer);
  }

  @Override
  public void stopTrading() {
    this.stopMerchantTrading();
  }

  @Override
  public int getNPCDataVersion() {
    return this.npcDataVersion;
  }

  @Override
  public void setNPCDataVersion(int version) {
    this.npcDataVersion = version;
  }

  @Override
  public SpawnGroupData finalizeSpawn(
      ServerLevelAccessor serverLevelAccessor,
      DifficultyInstance difficulty,
      EntitySpawnReason entitySpawnReason,
      SpawnGroupData spawnGroupData) {
    AttributeHandler.handleDefaultAttributes(this);
    boolean leftHanded = this.isLeftHanded();
    SpawnGroupData result =
        this.finalizeEasyNPCSpawn(
            SpawnRandomnessHandler.finalizeSpawnKeepingEquipment(
                this,
                () ->
                    super.finalizeSpawn(
                        serverLevelAccessor,
                        difficulty,
                        entitySpawnReason,
                        this.getVanillaSpawnGroupData(spawnGroupData))));
    // Mob.finalizeSpawn makes 5% of all mobs left-handed, also over preset data (#349).
    this.setLeftHanded(leftHanded);
    this.refreshDimensions();
    return result;
  }

  @Override
  protected void populateDefaultEquipmentEnchantments(
      ServerLevelAccessor serverLevelAccessor,
      RandomSource randomSource,
      DifficultyInstance difficulty) {}

  // Vanilla conversions, e.g. by lightning or drowning, would replace the NPC with a plain mob.
  @Override
  public <T extends Mob> T convertTo(
      EntityType<T> entityType,
      ConversionParams conversionParams,
      EntitySpawnReason entitySpawnReason,
      ConversionParams.AfterConversion<T> afterConversion) {
    return null;
  }

  @Override
  public void handleEasyNPCJoinEvent(EasyNPC<?> easyNPC) {
    this.onEasyNPCJoinUpdateObjective(easyNPC);
  }

  @Override
  public void handleEasyNPCLeaveEvent(EasyNPC<?> easyNPC) {
    this.onEasyNPCLeaveUpdateObjective(easyNPC);
  }

  @Override
  public void handlePlayerJoinEvent(ServerPlayer serverPlayer) {
    this.onPlayerJoinUpdateObjective(serverPlayer);
  }

  @Override
  public void handlePlayerLeaveEvent(ServerPlayer serverPlayer) {
    this.onPlayerLeaveUpdateObjective(serverPlayer);
  }

  @Override
  public void handleLivingEntityJoinEvent(LivingEntity livingEntity) {
    this.onLivingEntityJoinUpdateObjective(livingEntity);
  }

  @Override
  public void handleLivingEntityLeaveEvent(LivingEntity livingEntity) {
    this.onLivingEntityLeaveUpdateObjective(livingEntity);
  }

  @Override
  public boolean canUseNonMeleeWeapon(ItemStack projectileWeaponItem) {
    return AttackHandler.canUseNonMeleeWeapon(projectileWeaponItem);
  }

  @Override
  public long getPersistentAngerEndTime() {
    return this.persistentAngerEndTime;
  }

  @Override
  public void setPersistentAngerEndTime(long persistentAngerEndTime) {
    this.persistentAngerEndTime = persistentAngerEndTime;
  }

  public EntityReference<LivingEntity> getPersistentAngerTarget() {
    return this.persistentAngerTarget;
  }

  @Override
  public void setPersistentAngerTarget(EntityReference<LivingEntity> targetReference) {
    this.persistentAngerTarget = targetReference;
  }

  @Override
  public void startPersistentAngerTimer() {
    this.setTimeToRemainAngry(PERSISTENT_ANGER_TIME.sample(this.random));
  }

  @Override
  public GoalSelector getEntityGoalSelector() {
    return this.goalSelector;
  }

  @Override
  public GoalSelector getEntityTargetSelector() {
    return this.targetSelector;
  }

  @Override
  public <T> void defineSynchedEntityData(
      Builder builder, SynchedDataIndex synchedDataIndex, T defaultData) {
    if (this.synchedEntityData == null) {
      this.synchedEntityData = new SynchedEntityData(this, entityDataAccessorMap);
    }
    this.synchedEntityData.define(builder, synchedDataIndex, defaultData);
  }

  @Override
  public <T> void setSynchedEntityData(
      SynchedDataIndex synchedDataIndex, T data, boolean forceUpdate) {
    if (synchedDataIndex.persistent) {
      this.markNPCDataUpdated(synchedDataIndex);
    }
    this.synchedEntityData.set(synchedDataIndex, data, forceUpdate);
  }

  @Override
  public <T> T getSynchedEntityData(SynchedDataIndex synchedDataIndex) {
    return this.synchedEntityData.get(synchedDataIndex);
  }

  @Override
  public void defineServerEntityData() {
    this.serverEntityData = new ServerEntityData(this);
  }

  @Override
  public ServerEntityData getServerEntityData() {
    if (this.serverEntityData == null) {
      this.defineServerEntityData();
    }
    return this.serverEntityData;
  }

  @Override
  public boolean canBeLeashed() {
    return super.canBeLeashed()
        && this.getEntityAttributes().getInteractionAttributes().canBeLeashed();
  }

  @Override
  public boolean isAttackable() {
    return this.getEntityAttributes().getCombatAttributes().isAttackableByPlayers()
        || this.getEntityAttributes().getCombatAttributes().isAttackableByFactions();
  }

  @Override
  public boolean isPushable() {
    return !this.isImmovable()
        && this.getEntityAttributes().getInteractionAttributes().isPushable();
  }

  @Override
  public boolean canBeHitByProjectile() {
    return this.getEntityAttributes().getInteractionAttributes().canBeHitByProjectile()
        && this.isAlive();
  }

  @Override
  protected boolean canRide(Entity entity) {
    return !this.getEntityAttributes().getInteractionAttributes().blockVehicleMounting()
        && super.canRide(entity);
  }

  @Override
  protected void pushEntities() {
    if (!this.isImmovable()
        && this.getEntityAttributes().getInteractionAttributes().pushEntities()) {
      super.pushEntities();
    }
  }

  @Override
  public boolean isInvulnerable() {
    return this.getEntityAttributes().getCombatAttributes().isInvulnerable();
  }

  @Override
  public void knockback(
      double strength,
      double x,
      double z,
      DamageSource damageSource,
      float damage,
      boolean comesFromEffect) {
    if (this.isImmovable()
        || this.getEntityAttributes().getCombatAttributes().isKnockbackResistant()) {
      return;
    }

    super.knockback(strength, x, z, damageSource, damage, comesFromEffect);
  }

  @Override
  public void jumpFromGround() {
    if (this.getEntityAttributes().getMovementAttributes().canJump()) {
      super.jumpFromGround();
    }
  }

  @Override
  public boolean ignoreExplosion(Explosion explosion) {
    return this.getEntityAttributes().getCombatAttributes().isExplosionResistant()
        || super.ignoreExplosion(explosion);
  }

  @Override
  public boolean isInvulnerableTo(ServerLevel serverLevel, DamageSource damageSource) {
    return AttackHandler.handleIsInvulnerableTo(
        this, damageSource, super.isInvulnerableTo(serverLevel, damageSource));
  }

  @Override
  public boolean canAttack(LivingEntity livingEntity) {
    return AttackHandler.handleCanAttack(this, livingEntity, super.canAttack(livingEntity));
  }

  @Override
  public void playAmbientSound() {
    this.playDefaultAmbientSound();
  }

  @Override
  public int getAmbientSoundInterval() {
    return 240;
  }

  @Override
  public void playHurtSound(DamageSource damageSource) {
    this.playDefaultHurtSound(damageSource);
  }

  @Override
  protected void playStepSound(BlockPos blockPos, BlockState blockState) {
    this.playDefaultStepSound(blockPos, blockState);
  }

  @Override
  public SoundEvent getDeathSound() {
    return this.getDefaultDeathSound();
  }

  @Override
  public SoundEvent getConsumeSound(ItemStack itemStack) {
    Consumable consumable = itemStack.get(DataComponents.CONSUMABLE);
    SoundEvent consumeSound =
        consumable != null ? consumable.sound().value() : SoundEvents.GENERIC_EAT.value();

    return this.getDefaultSoundEvent(
        itemStack.getUseAnimation() == ItemUseAnimation.DRINK ? SoundType.DRINKING : SoundType.EAT,
        consumeSound);
  }

  @Override
  protected SoundEvent getSwimSound() {
    return this.getDefaultSoundEvent(SoundType.SWIM, super.getSwimSound());
  }

  @Override
  public LivingEntity.Fallsounds getFallSounds() {
    LivingEntity.Fallsounds fallSounds = super.getFallSounds();
    return new LivingEntity.Fallsounds(
        this.getDefaultSoundEvent(SoundType.FALL_DAMAGE_SMALL, fallSounds.small()),
        this.getDefaultSoundEvent(SoundType.FALL_DAMAGE_BIG, fallSounds.big()));
  }

  @Override
  protected void handlePortal() {
    if (this.getEntityAttributes().getMovementAttributes().canUseNetherPortal()) {
      super.handlePortal();
    }
  }

  @Override
  public boolean removeWhenFarAway(double distance) {
    return false;
  }

  @Override
  public void baseTick() {
    super.baseTick();

    if (this.isClientSideInstance() || !this.isAlive()) {
      return;
    }

    this.handleCustomObjectiveBaseTick();

    this.handleBaseTick();
  }

  @Override
  public void travel(Vec3 vec3) {
    if (this instanceof BaseEasyNPC<?> baseEasyNPC
        && baseEasyNPC.skipsTravelWithoutTravelObjectives()
        && !this.hasTravelTargetObjectives()) {
      this.handleNavigationTravelEvent(vec3);
      this.calculateEntityAnimation(false);
      return;
    }

    if (this.anchorImmovablePosition()) {
      return;
    }

    this.handleNavigationTravelEvent(vec3);
    if (this.canSkipIdleTravel(vec3)) {
      this.calculateEntityAnimation(false);
      return;
    }

    super.travel(vec3);
  }

  @Override
  public boolean isSaddled() {
    return this.hasVariantTypeSaddled();
  }

  @Override
  public ConfigurationData getConfigurationData() {
    return ConfigurationData.RAW;
  }

  @Override
  public SkinModel getSkinModel() {
    return SkinModel.ZOMBIE;
  }

  @Override
  public ModelType getModelType() {
    return ModelType.ZOMBIE;
  }

  @Override
  public Enum<?>[] getSkinVariantTypes() {
    return ZombieSkinVariant.values();
  }

  @Override
  public Enum<?> getDefaultSkinVariantType() {
    return ZombieSkinVariant.ZOMBIE;
  }

  @Override
  public Enum<?> getSkinVariantType(String name) {
    try {
      return ZombieSkinVariant.valueOf(name);
    } catch (IllegalArgumentException e) {
      return this.getDefaultSkinVariantType();
    }
  }

  @Override
  protected void defineSynchedData(Builder builder) {
    super.defineSynchedData(builder);
    this.defineEasyNPCBaseSyncedData(builder);
    this.defineEasyNPCBaseServerSideData();
  }

  @Override
  public void onSyncedDataUpdated(EntityDataAccessor<?> entityDataAccessor) {
    super.onSyncedDataUpdated(entityDataAccessor);

    if (entityDataAccessor.equals(entityDataAccessorMap.get(SynchedDataIndex.MODEL_ROOT_DATA))) {
      this.refreshDimensions();
    }
  }

  @Override
  public void recreateFromPacket(ClientboundAddEntityPacket addEntityPacket) {
    super.recreateFromPacket(addEntityPacket);

    // Entity(EntityType, Level) caches EntityType.getDimensions without calling getDimensions.
    this.refreshDimensions();
  }

  @Override
  public void addAdditionalSaveData(ValueOutput valueOutput) {
    super.addAdditionalSaveData(valueOutput);
    this.addPersistentAngerSaveData(valueOutput);
    this.addEasyNPCBaseAdditionalSaveData(valueOutput, this.registryAccess());
  }

  @Override
  public void readAdditionalSaveData(ValueInput valueInput) {
    super.readAdditionalSaveData(valueInput);
    this.readPersistentAngerSaveData(this.level(), valueInput);
    this.readEasyNPCBaseAdditionalSaveData(valueInput, this.registryAccess());
  }

  @Override
  public void load(ValueInput valueInput) {
    super.load(valueInput);

    // Runs while Entity#firstTick is true, so Entity.refreshDimensions skips its block push-out.
    this.refreshDimensions();
  }

  @Override
  public EntityDimensions getDefaultDimensions(Pose pose) {
    return this.applyModelScale(super.getDefaultDimensions(pose));
  }

  // TEMPLATE_INSERT:METHODS

  @Override
  protected BodyRotationControl createBodyControl() {
    return new EasyNPCBodyRotationControl(this);
  }

  @Override
  protected PathNavigation createNavigation(Level level) {
    // Called from the Mob constructor, where the synched data may not exist yet. The navigation is
    // rebuilt on the first base tick, so falling back to the vanilla navigation is safe here.
    if (this.synchedEntityData == null) {
      return super.createNavigation(level);
    }

    return switch (this.getNavigationType()) {
      case FLYING -> new FlyingPathNavigation(this, level);
      case AQUATIC -> new EasyNPCWaterBoundPathNavigation(this, level);
      default -> super.createNavigation(level);
    };
  }

  @Override
  public NavigationType getAppliedNavigationType() {
    return this.appliedNavigationType;
  }

  @Override
  public void refreshNavigation() {
    if (this.defaultMoveControl == null) {
      this.defaultMoveControl = this.moveControl;
    }
    if (this.defaultLookControl == null) {
      this.defaultLookControl = this.lookControl;
    }

    NavigationType navigationType = this.getNavigationType();
    this.navigation = this.createNavigation(this.level());
    switch (navigationType) {
      case FLYING -> {
        this.moveControl = new EasyNPCFlyingMoveControl(this);
        this.lookControl = this.defaultLookControl;
      }
      case AQUATIC -> {
        this.moveControl = new EasyNPCSwimmingMoveControl(this);
        this.lookControl = new EasyNPCSwimmingLookControl(this);
      }
      default -> {
        this.moveControl = this.defaultMoveControl;
        this.lookControl = this.defaultLookControl;
      }
    }
    if (navigationType != NavigationType.FLYING) {
      this.restoreGravityFromAttributes();
    }
    this.setPathfindingMalus(
        PathType.WATER,
        navigationType == NavigationType.AQUATIC ? 0.0F : PathType.WATER.getMalus());
    this.appliedNavigationType = navigationType;
    this.refreshGroundNavigation();
    this.navigation.stop();
  }

  @Override
  public boolean equals(Object object) {
    if (this == object) {
      return true;
    }

    if (!(object instanceof EasyNPCBase<?> easyNPCBase)) {
      return false;
    }

    return Objects.equals(this.getUUID(), easyNPCBase.getEntityUUID());
  }

  @Override
  public int hashCode() {
    return hash(this.getUUID());
  }

  @Override
  public boolean isCustomNameVisible() {
    return VisibilityHandler.handleIsCustomNameVisible(this, super.isCustomNameVisible());
  }
}
