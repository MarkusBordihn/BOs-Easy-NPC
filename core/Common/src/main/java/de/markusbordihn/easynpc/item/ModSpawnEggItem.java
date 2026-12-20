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

package de.markusbordihn.easynpc.item;

import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.npc.easymodelentities.EasyModelNPC;
import de.markusbordihn.easynpc.handler.OwnerHandler;
import de.markusbordihn.easynpc.network.components.TextComponent;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.function.Consumer;
import java.util.function.Supplier;
import net.minecraft.ChatFormatting;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.locale.Language;
import net.minecraft.network.chat.Component;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.EntitySpawnReason;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.flag.FeatureFlagSet;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.SpawnEggItem;
import net.minecraft.world.item.TooltipFlag;
import net.minecraft.world.item.component.TooltipDisplay;
import net.minecraft.world.item.context.UseOnContext;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.gameevent.GameEvent;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class ModSpawnEggItem extends SpawnEggItem {

  public static final String SUFFIX = "_spawn_egg";
  // The type name "Easy Model NPC" already contains the "NPC" of the generic spawn egg name.
  private static final String EASY_MODEL_NPC_SPAWN_EGG =
      Constants.ITEM_PREFIX + EasyModelNPC.ID + SUFFIX;
  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final List<ModSpawnEggItem> SPAWN_EGG_ITEMS = new ArrayList<>();
  private final Supplier<? extends EntityType<? extends Mob>> typeSupplier;

  public ModSpawnEggItem(EntityType<? extends Mob> entityType, Properties properties) {
    this(() -> entityType, properties);
  }

  public ModSpawnEggItem(
      Supplier<? extends EntityType<? extends Mob>> entityType, Properties properties) {
    super(properties);
    this.typeSupplier = entityType;
    SPAWN_EGG_ITEMS.add(this);
  }

  // SpawnEggItem.byId misses eggs created without an entity type, see loader SpawnEggItemMixin.
  public static ModSpawnEggItem byEntityType(EntityType<?> entityType) {
    for (ModSpawnEggItem spawnEggItem : SPAWN_EGG_ITEMS) {
      if (spawnEggItem.typeSupplier.get() == entityType) {
        return spawnEggItem;
      }
    }
    return null;
  }

  @Override
  public Component getName(ItemStack itemStack) {
    String descriptionId = this.getDescriptionId();
    if (descriptionId.contains(SUFFIX) && !descriptionId.equals(EASY_MODEL_NPC_SPAWN_EGG)) {
      return TextComponent.getTranslatedTextRaw(
          Constants.ITEM_PREFIX + "spawn_egg",
          TextComponent.getTranslatedTextRaw(
              this.getDescriptionId()
                  .replace(Constants.ITEM_PREFIX, Constants.ENTITY_PREFIX)
                  .replace(SUFFIX, "")));
    }

    return TextComponent.getTranslatedTextRaw(this.getDescriptionId());
  }

  public EntityType<?> getType(ItemStack itemStack) {
    return this.typeSupplier.get();
  }

  @Override
  public FeatureFlagSet requiredFeatures() {
    return this.typeSupplier.get().requiredFeatures();
  }

  @Override
  public InteractionResult useOn(UseOnContext context) {
    Level level = context.getLevel();
    if (!(level instanceof ServerLevel)) {
      return InteractionResult.SUCCESS;
    }

    Player player = context.getPlayer();
    ItemStack itemStack = context.getItemInHand();
    BlockPos blockPos = context.getClickedPos();
    Direction direction = context.getClickedFace();
    BlockState blockState = level.getBlockState(blockPos);
    BlockPos spawnPosition;
    if (blockState.getCollisionShape(level, blockPos).isEmpty()) {
      spawnPosition = blockPos;
    } else {
      spawnPosition = blockPos.relative(direction);
    }

    EntityType<?> entityType = this.getType(itemStack);
    Entity entity =
        entityType.spawn(
            (ServerLevel) level,
            itemStack,
            context.getPlayer(),
            spawnPosition,
            EntitySpawnReason.SPAWN_ITEM_USE,
            true,
            !Objects.equals(blockPos, spawnPosition) && direction == Direction.UP);

    if (entity != null) {
      if (entity instanceof EasyNPC<?> easyNPC && player != null) {
        OwnerHandler.setOwner(easyNPC, player);
      }

      itemStack.shrink(1);
      level.gameEvent(context.getPlayer(), GameEvent.ENTITY_PLACE, blockPos);
    }

    return InteractionResult.CONSUME;
  }

  @Override
  public void appendHoverText(
      ItemStack itemStack,
      Item.TooltipContext tooltipContext,
      TooltipDisplay tooltipDisplay,
      Consumer<Component> consumer,
      TooltipFlag tooltipFlag) {
    super.appendHoverText(itemStack, tooltipContext, tooltipDisplay, consumer, tooltipFlag);

    String descriptionId = this.getDescriptionId();
    String entityId = descriptionId.replace(Constants.ITEM_PREFIX, "").replace(SUFFIX, "");
    String tooltipKey = Constants.TOOLTIP_PREFIX + "spawn_egg." + entityId;
    if (Language.getInstance().has(tooltipKey)) {
      consumer.accept(
          TextComponent.getTranslatedTextRaw(tooltipKey).withStyle(ChatFormatting.GRAY));
    }
  }
}
