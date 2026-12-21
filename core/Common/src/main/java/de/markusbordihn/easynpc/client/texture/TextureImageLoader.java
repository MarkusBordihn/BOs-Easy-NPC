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
import de.markusbordihn.easynpc.data.skin.SkinModel;
import de.markusbordihn.easynpc.validator.PngFileValidator;
import java.io.ByteArrayInputStream;
import java.io.File;
import java.nio.file.Files;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class TextureImageLoader {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final String LOG_PREFIX = "[Texture Image Loader]";

  private TextureImageLoader() {}

  private static boolean usesPlayerSkinLayout(SkinModel skinModel) {
    return skinModel == SkinModel.HUMANOID || skinModel == SkinModel.HUMANOID_SLIM;
  }

  static NativeImage getNativeImageForSkinModel(SkinModel skinModel, File file) {
    return processSkinModelImage(skinModel, getNativeImage(file, false));
  }

  static NativeImage getNativeImageForSkinModel(
      SkinModel skinModel, byte[] pngBytes, Object textureSource) {
    return processSkinModelImage(skinModel, getNativeImage(pngBytes, false, textureSource));
  }

  static NativeImage processSkinModelImage(SkinModel skinModel, NativeImage nativeImage) {
    if (nativeImage == null) {
      return null;
    }

    if (usesPlayerSkinLayout(skinModel)) {
      return processPlayerSkin(nativeImage);
    }

    if (skinModel == SkinModel.FAIRY) {
      return LegacyFairySkinConverter.convertLegacyLayout(nativeImage);
    }

    return nativeImage;
  }

  public static NativeImage getNativeImage(File file, boolean legacySupport) {
    if (file.length() > PngFileValidator.MAX_FILE_SIZE) {
      log.error(
          "{} Ignoring texture file {} larger than {} bytes",
          LOG_PREFIX,
          file,
          PngFileValidator.MAX_FILE_SIZE);
      return null;
    }

    try {
      return getNativeImage(Files.readAllBytes(file.toPath()), legacySupport, file);
    } catch (Exception exception) {
      log.error(
          "{} Unable to get native image for file {} because of:", LOG_PREFIX, file, exception);
      return null;
    }
  }

  private static NativeImage getNativeImage(
      byte[] pngBytes, boolean legacySupport, Object textureSource) {
    PngFileValidator.Result validationResult = PngFileValidator.sanitize(pngBytes);
    if (!validationResult.isValid()) {
      log.error(
          "{} Ignoring texture {}: {}",
          LOG_PREFIX,
          textureSource,
          validationResult.rejectionReason());
      return null;
    }

    NativeImage nativeImage;
    try {
      nativeImage = NativeImage.read(new ByteArrayInputStream(validationResult.pngBytes()));
    } catch (Exception exception) {
      log.error(
          "{} Unable to get native image for {} because of:", LOG_PREFIX, textureSource, exception);
      return null;
    }

    return legacySupport ? processPlayerSkin(nativeImage) : nativeImage;
  }

  public static NativeImage processPlayerSkin(NativeImage nativeImage) {
    if (nativeImage.getWidth() == 64 && nativeImage.getHeight() == 32) {
      log.info("{} Processing legacy image {} from 64x32 to 64x64 ...", LOG_PREFIX, nativeImage);
      return getNativeImageFromLegacyImage(nativeImage);
    }

    // Modern 64x64 skins keep their alpha channel untouched, because resource packs like
    // Fresh Moves store animation data in otherwise transparent pixels of the base layer.
    return nativeImage;
  }

  private static void applySkinAlphaCorrections(NativeImage nativeImage) {
    setNoAlpha(nativeImage, 0, 0, 32, 16);
    removeOpaqueTransparency(nativeImage, 32, 0, 64, 32);
    setNoAlpha(nativeImage, 0, 16, 64, 32);
    setNoAlpha(nativeImage, 16, 48, 48, 64);
  }

  private static void setNoAlpha(NativeImage nativeImage, int fromX, int fromY, int toX, int toY) {
    for (int x = fromX; x < toX; x++) {
      for (int y = fromY; y < toY; y++) {
        nativeImage.setPixelRGBA(x, y, nativeImage.getPixelRGBA(x, y) | 0xFF000000);
      }
    }
  }

  private static void removeOpaqueTransparency(
      NativeImage nativeImage, int fromX, int fromY, int toX, int toY) {
    for (int x = fromX; x < toX; x++) {
      for (int y = fromY; y < toY; y++) {
        if ((nativeImage.getPixelRGBA(x, y) >> 24 & 0xFF) < 128) {
          return;
        }
      }
    }

    for (int x = fromX; x < toX; x++) {
      for (int y = fromY; y < toY; y++) {
        nativeImage.setPixelRGBA(x, y, nativeImage.getPixelRGBA(x, y) & 0xFFFFFF);
      }
    }
  }

  public static NativeImage getNativeImageFromLegacyImage(NativeImage legacyNativeImage) {
    NativeImage nativeImage = new NativeImage(64, 64, true);
    nativeImage.copyFrom(legacyNativeImage);
    legacyNativeImage.close();
    nativeImage.fillRect(0, 32, 64, 32, 0);
    nativeImage.copyRect(4, 16, 16, 32, 4, 4, true, false);
    nativeImage.copyRect(8, 16, 16, 32, 4, 4, true, false);
    nativeImage.copyRect(0, 20, 24, 32, 4, 12, true, false);
    nativeImage.copyRect(4, 20, 16, 32, 4, 12, true, false);
    nativeImage.copyRect(8, 20, 8, 32, 4, 12, true, false);
    nativeImage.copyRect(12, 20, 16, 32, 4, 12, true, false);
    nativeImage.copyRect(44, 16, -8, 32, 4, 4, true, false);
    nativeImage.copyRect(48, 16, -8, 32, 4, 4, true, false);
    nativeImage.copyRect(40, 20, 0, 32, 4, 12, true, false);
    nativeImage.copyRect(44, 20, -8, 32, 4, 12, true, false);
    nativeImage.copyRect(48, 20, -16, 32, 4, 12, true, false);
    nativeImage.copyRect(52, 20, -8, 32, 4, 12, true, false);
    applySkinAlphaCorrections(nativeImage);
    return nativeImage;
  }
}
