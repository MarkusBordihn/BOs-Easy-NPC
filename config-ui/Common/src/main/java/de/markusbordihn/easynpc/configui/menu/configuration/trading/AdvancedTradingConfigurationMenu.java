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

import de.markusbordihn.easynpc.configui.handler.TradingContainerHandler;
import de.markusbordihn.easynpc.data.trading.TradingSettings;
import de.markusbordihn.easynpc.entity.easynpc.data.TradingDataCapable;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.world.Container;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.inventory.MenuType;

public class AdvancedTradingConfigurationMenu extends TradingConfigurationMenu {

  public static final int TRADING_OFFERS_PER_PAGE = 5;
  public static final int TRADING_START_POSITION_X = 22;
  public static final int TRADING_START_POSITION_Y = 40;

  public AdvancedTradingConfigurationMenu(
      final MenuType<?> menuType, final int containerId, final Inventory playerInventory) {
    this(menuType, containerId, playerInventory, new CompoundTag());
  }

  public AdvancedTradingConfigurationMenu(
      final MenuType<?> menuType,
      int containerId,
      final Inventory playerInventory,
      final CompoundTag data) {
    this(
        menuType,
        containerId,
        playerInventory,
        new SimpleContainer(TradingSettings.ADVANCED_TRADING_OFFERS * SLOTS_PER_TRADING_OFFER),
        data);
  }

  public AdvancedTradingConfigurationMenu(
      final MenuType<?> menuType,
      final int windowId,
      final Inventory playerInventory,
      final Container tradingContainer,
      final CompoundTag data) {
    super(
        menuType,
        windowId,
        playerInventory,
        tradingContainer,
        TradingSettings.ADVANCED_TRADING_OFFERS,
        data);

    int firstTradingOffer = this.getPageIndex() * TRADING_OFFERS_PER_PAGE;
    int slotPositionY = TRADING_START_POSITION_Y;
    for (int tradingOffer = firstTradingOffer;
        tradingOffer < firstTradingOffer + TRADING_OFFERS_PER_PAGE
            && tradingOffer < TradingSettings.ADVANCED_TRADING_OFFERS;
        tradingOffer++) {
      this.addTradingOfferSlots(
          tradingOffer,
          TRADING_START_POSITION_X,
          TRADING_START_POSITION_X + TRADING_SLOT_SIZE * 2,
          TRADING_START_POSITION_X + TRADING_SLOT_SIZE * 4,
          slotPositionY);
      slotPositionY += TRADING_SLOT_SIZE + 1;
    }

    this.addPlayerInventorySlots(playerInventory, 8, 156, 216);
  }

  @Override
  protected void saveTradingOffers(TradingDataCapable<?> tradingData) {
    TradingContainerHandler.setAdvancedTradingOffers(tradingData, this.tradingContainer);
  }

  public int getMaxPages() {
    return TradingSettings.ADVANCED_TRADING_OFFERS / TRADING_OFFERS_PER_PAGE;
  }
}
