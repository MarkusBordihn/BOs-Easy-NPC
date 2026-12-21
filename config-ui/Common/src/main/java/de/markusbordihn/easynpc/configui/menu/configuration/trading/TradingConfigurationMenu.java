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

package de.markusbordihn.easynpc.configui.menu.configuration.trading;

import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.configuration.trading.slot.ItemASlot;
import de.markusbordihn.easynpc.configui.menu.configuration.trading.slot.ItemBSlot;
import de.markusbordihn.easynpc.configui.menu.configuration.trading.slot.ItemResultSlot;
import de.markusbordihn.easynpc.entity.easynpc.data.TradingDataCapable;
import de.markusbordihn.easynpc.security.NpcFeature;
import de.markusbordihn.easynpc.security.SecurityManager;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.Container;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.inventory.MenuType;
import net.minecraft.world.item.trading.MerchantOffer;
import net.minecraft.world.item.trading.MerchantOffers;

public abstract class TradingConfigurationMenu extends ConfigurationMenu {

  public static final int TRADING_SLOT_SIZE = 18;

  protected static final int SLOTS_PER_TRADING_OFFER = 3;

  protected final Container tradingContainer;

  protected TradingConfigurationMenu(
      final MenuType<?> menuType,
      final int containerId,
      final Inventory playerInventory,
      final Container tradingContainer,
      final int maxTradingOffers,
      final CompoundTag data) {
    super(menuType, containerId, playerInventory, data);

    checkContainerSize(tradingContainer, maxTradingOffers * SLOTS_PER_TRADING_OFFER);
    this.tradingContainer = tradingContainer;

    if (!this.level.isClientSide()) {
      this.loadTradingOffers(maxTradingOffers);
    }
  }

  private void loadTradingOffers(int maxTradingOffers) {
    MerchantOffers merchantOffers = this.getEasyNPC().getEasyNPCTradingData().getTradingOffers();
    if (merchantOffers == null) {
      return;
    }

    int numberOfTradingOffers = Math.min(maxTradingOffers, merchantOffers.size());
    for (int tradingOffer = 0; tradingOffer < numberOfTradingOffers; tradingOffer++) {
      MerchantOffer merchantOffer = merchantOffers.get(tradingOffer);
      int slotIndex = tradingOffer * SLOTS_PER_TRADING_OFFER;
      this.tradingContainer.setItem(slotIndex, merchantOffer.getBaseCostA());
      this.tradingContainer.setItem(slotIndex + 1, merchantOffer.getCostB());
      this.tradingContainer.setItem(slotIndex + 2, merchantOffer.getResult());
    }
  }

  protected void addTradingOfferSlots(
      int tradingOffer, int itemALeft, int itemBLeft, int resultLeft, int top) {
    int slotIndex = tradingOffer * SLOTS_PER_TRADING_OFFER;
    this.addSlot(new ItemASlot(this, this.tradingContainer, slotIndex, itemALeft, top));
    this.addSlot(new ItemBSlot(this, this.tradingContainer, slotIndex + 1, itemBLeft, top));
    this.addSlot(new ItemResultSlot(this, this.tradingContainer, slotIndex + 2, resultLeft, top));
  }

  protected abstract void saveTradingOffers(TradingDataCapable<?> tradingData);

  public void setTradingChanged() {
    if (this.level.isClientSide()) {
      return;
    }

    if (!(this.player instanceof ServerPlayer serverPlayer)
        || !SecurityManager.checkFeatureAccess(serverPlayer, this.getEasyNPC(), NpcFeature.TRADING)
            .allowed()) {
      return;
    }

    this.saveTradingOffers(this.getEasyNPC().getEasyNPCTradingData());
  }
}
