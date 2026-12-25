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

package de.markusbordihn.easynpc.mixin.renderer;

import com.mojang.blaze3d.vertex.PoseStack;
import de.markusbordihn.easynpc.client.model.EasyNPCModel;
import de.markusbordihn.easynpc.client.renderer.entity.EasyNPCRenderVisibility;
import de.markusbordihn.easynpc.client.renderer.entity.NameTagRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.SpeechBubbleRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.state.EasyNPCRenderStateExtension;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import net.minecraft.client.renderer.SubmitNodeCollector;
import net.minecraft.client.renderer.culling.Frustum;
import net.minecraft.client.renderer.entity.EntityRenderer;
import net.minecraft.client.renderer.entity.state.EntityRenderState;
import net.minecraft.client.renderer.state.level.CameraRenderState;
import net.minecraft.core.BlockPos;
import net.minecraft.world.entity.Entity;
import org.spongepowered.asm.mixin.Mixin;
import org.spongepowered.asm.mixin.injection.At;
import org.spongepowered.asm.mixin.injection.Inject;
import org.spongepowered.asm.mixin.injection.callback.CallbackInfo;
import org.spongepowered.asm.mixin.injection.callback.CallbackInfoReturnable;

@Mixin(EntityRenderer.class)
public class EasyNPCEntityRendererMixin<T extends Entity, S extends EntityRenderState> {

  @Inject(method = "shouldRender", at = @At("HEAD"), cancellable = true)
  private void forceRenderBeforeCulling(
      T entity,
      Frustum frustum,
      double x,
      double y,
      double z,
      float partialTicks,
      CallbackInfoReturnable<Boolean> callbackInfoReturnable) {
    if (EasyNPCRenderVisibility.isRenderForced(entity)) {
      callbackInfoReturnable.setReturnValue(true);
    }
  }

  @Inject(method = "shouldRender", at = @At("RETURN"), cancellable = true)
  private void hideAfterCulling(
      T entity,
      Frustum frustum,
      double x,
      double y,
      double z,
      float partialTicks,
      CallbackInfoReturnable<Boolean> callbackInfoReturnable) {
    if (callbackInfoReturnable.getReturnValueZ()
        && EasyNPCRenderVisibility.isRenderHidden(entity)) {
      callbackInfoReturnable.setReturnValue(false);
    }
  }

  @Inject(method = "getBlockLightLevel", at = @At("HEAD"), cancellable = true)
  private void onGetBlockLightLevel(
      T entity, BlockPos blockPos, CallbackInfoReturnable<Integer> callbackInfoReturnable) {
    if (entity instanceof EasyNPC<?> easyNPC) {
      EasyNPCModel.getFixedEntityLightLevel(easyNPC.getEasyNPCDisplayAttributeData())
          .ifPresent(callbackInfoReturnable::setReturnValue);
    }
  }

  @Inject(method = "submitNameDisplay", at = @At("HEAD"), cancellable = true)
  private void onSubmitNameDisplay(
      S renderState,
      PoseStack poseStack,
      SubmitNodeCollector submitNodeCollector,
      CameraRenderState cameraRenderState,
      CallbackInfo callbackInfo) {
    if (renderState instanceof EasyNPCRenderStateExtension extension
        && extension.getEasyNPC() != null) {
      NameTagRenderer.submit(renderState, poseStack, submitNodeCollector, cameraRenderState);
      callbackInfo.cancel();
    }
  }

  // Deliberately not attached to submitNameDisplay, which vanilla only calls for a visible name
  // tag.
  @Inject(method = "submit", at = @At("TAIL"))
  private void onSubmit(
      S renderState,
      PoseStack poseStack,
      SubmitNodeCollector submitNodeCollector,
      CameraRenderState cameraRenderState,
      CallbackInfo callbackInfo) {
    SpeechBubbleRenderer.submit(renderState, poseStack, submitNodeCollector, cameraRenderState);
  }
}
