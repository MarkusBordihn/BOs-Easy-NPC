/*
 * Copyright 2022 Markus Bordihn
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

package de.markusbordihn.easynpc.client.texture;

import com.mojang.blaze3d.platform.NativeImage;
import de.markusbordihn.easynpc.Constants;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import net.minecraft.client.Minecraft;
import net.minecraft.client.renderer.texture.ExternalTextureProvider;
import net.minecraft.client.renderer.texture.TextureResources;
import net.minecraft.resources.Identifier;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class TextureRegistrationHelper {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final String LOG_PREFIX = "[Texture Registration Helper]";
  private static final Map<Identifier, TextureResources> REGISTERED_TEXTURES = new HashMap<>();

  private TextureRegistrationHelper() {}

  public static Identifier registerTexture(
      TextureModelKey textureModelKey, NativeImage nativeImage) {
    return TextureRegistrationQueue.getInstance().register(textureModelKey, nativeImage);
  }

  public static CompletableFuture<Identifier> registerTextureAsync(
      TextureModelKey textureModelKey, NativeImage nativeImage) {
    return TextureRegistrationQueue.getInstance().registerAsync(textureModelKey, nativeImage);
  }

  static Identifier registerTextureOnCurrentThread(
      TextureModelKey textureModelKey, NativeImage nativeImage) {
    TextureResources textureResources;
    try (nativeImage) {
      textureResources =
          TextureResources.from2dImage(textureModelKey::getResourceName, nativeImage);
      log.info(
          "{} Uploaded texture {} with image {}.", LOG_PREFIX, textureModelKey, nativeImage);
    } catch (Exception exception) {
      log.error(
          "{} Unable to create dynamic texture for {}:", LOG_PREFIX, textureModelKey, exception);
      return null;
    }

    Identifier resourceLocation =
        Identifier.parse(TextureNameHelper.getResourceName(textureModelKey));
    Minecraft.getInstance()
        .getTextureManager()
        .registerProvider(resourceLocation, new ExternalTextureProvider(textureResources));
    // ExternalTextureProvider#releaseTexture is a no-op, as in vanilla SkinTextureDownloader.
    TextureResources replacedTextureResources =
        REGISTERED_TEXTURES.put(resourceLocation, textureResources);
    if (replacedTextureResources != null) {
      replacedTextureResources.close();
    }
    log.info("{} Registered texture {} with {}.", LOG_PREFIX, textureModelKey, resourceLocation);

    return resourceLocation;
  }
}
