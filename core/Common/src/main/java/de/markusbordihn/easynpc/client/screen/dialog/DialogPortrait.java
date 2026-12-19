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

package de.markusbordihn.easynpc.client.screen.dialog;

import com.mojang.blaze3d.platform.NativeImage;
import com.mojang.blaze3d.systems.RenderSystem;
import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.client.screen.components.Graphics;
import de.markusbordihn.easynpc.data.dialog.DialogAvatarType;
import java.io.IOException;
import java.io.InputStream;
import java.util.Optional;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphics;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.server.packs.resources.Resource;
import net.minecraft.world.item.ItemStack;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

final class DialogPortrait {

  private static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final int SIZE_AT_DEFAULT_SCALE = 56;
  private static final int DEFAULT_SCALE = 50;
  private static final int ITEM_SIZE = 16;
  private static final String[] MISSING_PORTRAIT_PIXELS = {
    "########",
    "#.????.#",
    "#??..??#",
    "#....??#",
    "#...??.#",
    "#......#",
    "#...??.#",
    "########"
  };
  private static final int MISSING_PORTRAIT_OUTLINE_COLOR = 0xFF373737;
  private static final int MISSING_PORTRAIT_FACE_COLOR = 0xFF8B8B8B;
  private static final int MISSING_PORTRAIT_MARK_COLOR = 0xFFFFFFFF;

  private final ResourceLocation texture;
  private final int textureWidth;
  private final int textureHeight;
  private final ItemStack itemStack;

  private DialogPortrait(
      ResourceLocation texture, int textureWidth, int textureHeight, ItemStack itemStack) {
    this.texture = texture;
    this.textureWidth = textureWidth;
    this.textureHeight = textureHeight;
    this.itemStack = itemStack;
  }

  static DialogPortrait resolve(DialogAvatarType avatarType, ResourceLocation avatarSource) {
    return switch (avatarType) {
      case TEXTURE -> resolveTexture(avatarSource);
      case ITEM -> resolveItem(avatarSource);
      default -> null;
    };
  }

  private static DialogPortrait missing(DialogAvatarType avatarType, ResourceLocation source) {
    log.warn("Unable to find {} {} for dialog portrait", avatarType, source);
    return new DialogPortrait(null, 0, 0, ItemStack.EMPTY);
  }

  private static DialogPortrait resolveTexture(ResourceLocation texture) {
    if (texture == null) {
      return missing(DialogAvatarType.TEXTURE, null);
    }

    Optional<Resource> resource = Minecraft.getInstance().getResourceManager().getResource(texture);
    if (resource.isEmpty()) {
      return missing(DialogAvatarType.TEXTURE, texture);
    }

    try (InputStream inputStream = resource.get().open();
        NativeImage image = NativeImage.read(inputStream)) {
      return new DialogPortrait(texture, image.getWidth(), image.getHeight(), ItemStack.EMPTY);
    } catch (IOException e) {
      log.warn("Unable to read dialog portrait texture {}: {}", texture, e.getMessage());
      return missing(DialogAvatarType.TEXTURE, texture);
    }
  }

  private static DialogPortrait resolveItem(ResourceLocation item) {
    if (item == null || !BuiltInRegistries.ITEM.containsKey(item)) {
      return missing(DialogAvatarType.ITEM, item);
    }

    ItemStack itemStack = new ItemStack(BuiltInRegistries.ITEM.get(item));
    if (itemStack.isEmpty()) {
      return missing(DialogAvatarType.ITEM, item);
    }

    return new DialogPortrait(null, 0, 0, itemStack);
  }

  void render(GuiGraphics guiGraphics, int centerLeft, int centerTop, int scale) {
    int size = Math.max(1, SIZE_AT_DEFAULT_SCALE * scale / DEFAULT_SCALE);
    if (this.texture != null) {
      this.renderTexture(guiGraphics, centerLeft, centerTop, size);
    } else if (!this.itemStack.isEmpty()) {
      this.renderItem(guiGraphics, centerLeft, centerTop, size);
    } else {
      renderMissingPortrait(guiGraphics, centerLeft, centerTop, size);
    }
  }

  private void renderTexture(GuiGraphics guiGraphics, int centerLeft, int centerTop, int size) {
    int longestSide = Math.max(this.textureWidth, this.textureHeight);
    int width = Math.max(1, size * this.textureWidth / longestSide);
    int height = Math.max(1, size * this.textureHeight / longestSide);
    RenderSystem.enableBlend();
    RenderSystem.defaultBlendFunc();
    Graphics.blitStretched(
        guiGraphics,
        this.texture,
        centerLeft - width / 2,
        centerTop - height / 2,
        width,
        height,
        0,
        0,
        this.textureWidth,
        this.textureHeight,
        this.textureWidth,
        this.textureHeight);
    RenderSystem.disableBlend();
  }

  private void renderItem(GuiGraphics guiGraphics, int centerLeft, int centerTop, int size) {
    float itemScale = (float) size / ITEM_SIZE;
    guiGraphics.pose().pushPose();
    guiGraphics.pose().translate(centerLeft - size / 2f, centerTop - size / 2f, 0);
    guiGraphics.pose().scale(itemScale, itemScale, 1f);
    guiGraphics.renderItem(this.itemStack, 0, 0);
    guiGraphics.pose().popPose();
  }

  private static void renderMissingPortrait(
      GuiGraphics guiGraphics, int centerLeft, int centerTop, int size) {
    float pixelScale = (float) size / MISSING_PORTRAIT_PIXELS.length;
    guiGraphics.pose().pushPose();
    guiGraphics.pose().translate(centerLeft - size / 2f, centerTop - size / 2f, 0);
    guiGraphics.pose().scale(pixelScale, pixelScale, 1f);
    for (int row = 0; row < MISSING_PORTRAIT_PIXELS.length; row++) {
      String pixels = MISSING_PORTRAIT_PIXELS[row];
      for (int column = 0; column < pixels.length(); column++) {
        int color =
            switch (pixels.charAt(column)) {
              case '#' -> MISSING_PORTRAIT_OUTLINE_COLOR;
              case '?' -> MISSING_PORTRAIT_MARK_COLOR;
              default -> MISSING_PORTRAIT_FACE_COLOR;
            };
        guiGraphics.fill(column, row, column + 1, row + 1, color);
      }
    }
    guiGraphics.pose().popPose();
  }
}
