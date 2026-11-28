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

package de.markusbordihn.easynpc.client.renderer.entity.raw;

import de.markusbordihn.easynpc.api.model.CustomModelConfig;
import de.markusbordihn.easynpc.api.model.OriginalModelConfig;
import de.markusbordihn.easynpc.client.renderer.entity.EasyNPCEntityRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.layers.CustomModelRenderLayer;
import de.markusbordihn.easynpc.client.renderer.entity.layers.EasyNPCItemAttachmentLayer;
import de.markusbordihn.easynpc.data.skin.variant.ChickenSkinVariant;
import net.minecraft.client.model.animal.chicken.AdultChickenModel;
import net.minecraft.client.model.geom.ModelLayers;
import net.minecraft.client.renderer.entity.ChickenRenderer;
import net.minecraft.client.renderer.entity.EntityRendererProvider;
import net.minecraft.client.renderer.entity.state.ChickenRenderState;
import net.minecraft.resources.Identifier;

public class ChickenRawRenderer extends ChickenRenderer implements EasyNPCEntityRenderer {

  protected static final Identifier DEFAULT_TEXTURE = ChickenSkinVariant.WARM.getTextureLocation();

  private final OriginalModelConfig originalConfig;
  private final CustomModelConfig customConfig;

  public ChickenRawRenderer(EntityRendererProvider.Context context) {
    this(context, OriginalModelConfig.DEFAULT, CustomModelConfig.NONE);
  }

  public ChickenRawRenderer(
      EntityRendererProvider.Context context, OriginalModelConfig originalConfig) {
    this(context, originalConfig, CustomModelConfig.NONE);
  }

  public ChickenRawRenderer(
      EntityRendererProvider.Context context, CustomModelConfig customConfig) {
    this(context, OriginalModelConfig.DEFAULT, customConfig);
  }

  public ChickenRawRenderer(
      EntityRendererProvider.Context context,
      OriginalModelConfig originalConfig,
      CustomModelConfig customConfig) {
    super(context);
    this.originalConfig = originalConfig != null ? originalConfig : OriginalModelConfig.DEFAULT;
    this.customConfig = customConfig != null ? customConfig : CustomModelConfig.NONE;

    if (this.customConfig.hasCustomModel()) {
      this.addLayer(
          new CustomModelRenderLayer<>(
              this,
              new AdultChickenModel(context.getModelSet().bakeLayer(ModelLayers.CHICKEN)),
              this.customConfig));
    }
    this.addLayer(new EasyNPCItemAttachmentLayer<>(this));
  }

  @Override
  public OriginalModelConfig getOriginalModelConfig() {
    return this.originalConfig;
  }

  @Override
  public CustomModelConfig getCustomModelConfig() {
    return this.customConfig;
  }

  @Override
  public Identifier getTextureLocation(ChickenRenderState renderState) {
    return this.getTextureFromRenderStateWithConfig(renderState);
  }

  @Override
  public Identifier getDefaultTexture() {
    return DEFAULT_TEXTURE;
  }
}
