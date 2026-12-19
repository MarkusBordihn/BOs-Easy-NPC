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

package de.markusbordihn.easynpc.data.configuration;

import de.markusbordihn.easynpc.data.model.ModelPose;
import de.markusbordihn.easynpc.data.render.RenderType;
import de.markusbordihn.easynpc.data.trading.TradingDataSet;
import de.markusbordihn.easynpc.data.trading.TradingSettings;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.data.DialogDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.ModelDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.RenderDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.SkinDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.TradingDataCapable;
import net.minecraft.world.item.trading.MerchantOffer;
import net.minecraft.world.item.trading.MerchantOffers;

public class ConfigurationTypeHelper {

  private ConfigurationTypeHelper() {}

  public static ConfigurationType resolveConfigurationTypeAlias(
      final ConfigurationType configurationType, final EasyNPC<?> easyNPC) {
    if (!configurationType.isAlias()) {
      return configurationType;
    }

    if (configurationType == ConfigurationType.DIALOG) {
      DialogDataCapable<?> dialogData = easyNPC.getEasyNPCDialogData();
      if (dialogData != null && dialogData.getDialogDataSet() != null) {
        return switch (dialogData.getDialogDataSet().getType()) {
          case NONE -> ConfigurationType.NONE_DIALOG;
          case YES_NO -> ConfigurationType.YES_NO_DIALOG;
          case CUSTOM, STANDARD -> ConfigurationType.ADVANCED_DIALOG;
          default -> ConfigurationType.BASIC_DIALOG;
        };
      }
    } else if (configurationType == ConfigurationType.SKIN) {
      SkinDataCapable<?> skinData = easyNPC.getEasyNPCSkinData();
      return switch (skinData.getSkinType()) {
        case NONE, RESOURCE_LOCATION -> ConfigurationType.ADVANCED_SKIN;
        case PLAYER_SKIN -> ConfigurationType.PLAYER_SKIN;
        case SECURE_REMOTE_URL, INSECURE_REMOTE_URL -> ConfigurationType.URL_SKIN;
        case CUSTOM -> ConfigurationType.CUSTOM_SKIN;
        default -> ConfigurationType.DEFAULT_SKIN;
      };
    } else if (configurationType == ConfigurationType.TRADING) {
      TradingDataCapable<?> tradingData = easyNPC.getEasyNPCTradingData();
      TradingDataSet tradingDataSet = tradingData.getTradingDataSet();
      return switch (tradingDataSet.getType()) {
        case CUSTOM -> ConfigurationType.CUSTOM_TRADING;
        case NONE -> ConfigurationType.NONE_TRADING;
        default -> detectTradingConfigurationType(tradingData, tradingDataSet);
      };
    } else if (configurationType == ConfigurationType.POSE) {
      RenderDataCapable<?> renderData = easyNPC.getEasyNPCRenderData();
      if (renderData != null
          && renderData.getRenderDataEntry() != null
          && renderData.getRenderDataEntry().getRenderType() == RenderType.EASY_MODEL_ENTITY) {
        return ConfigurationType.CUSTOM_POSE;
      }

      ModelDataCapable<?> modelData = easyNPC.getEasyNPCModelData();
      if (modelData.getModelPose() == ModelPose.CUSTOM) {
        if (modelData.hasChangedModelScale()) {
          return ConfigurationType.CUSTOM_POSE;
        } else if (modelData.hasChangedModelRotation() || modelData.hasChangedModelPosition()) {
          return ConfigurationType.ADVANCED_POSE;
        }

        return ConfigurationType.BASIC_POSE;
      }

      return ConfigurationType.DEFAULT_POSE;
    }

    return configurationType;
  }

  private static ConfigurationType detectTradingConfigurationType(
      TradingDataCapable<?> tradingData, TradingDataSet tradingDataSet) {
    MerchantOffers offers = tradingData.getTradingOffers();
    if (offers == null || offers.isEmpty()) {
      return ConfigurationType.BASIC_TRADING;
    }

    if (offers.size() > TradingSettings.BASIC_TRADING_OFFERS) {
      return ConfigurationType.ADVANCED_TRADING;
    }

    int globalMaxUses = tradingDataSet.getMaxUses();
    int globalRewardedXP = tradingDataSet.getRewardedXP();
    for (int i = 0; i < offers.size(); i++) {
      MerchantOffer offer = offers.get(i);
      if (offer.getMaxUses() != globalMaxUses
          || offer.getXp() != globalRewardedXP
          || offer.getPriceMultiplier() != 1.0f
          || offer.getDemand() != 0
          || tradingDataSet.hasOfferAction(i)) {
        return ConfigurationType.ADVANCED_TRADING;
      }
    }
    return ConfigurationType.BASIC_TRADING;
  }
}
