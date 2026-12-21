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

package de.markusbordihn.easynpc.client.texture;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;

import com.mojang.blaze3d.platform.NativeImage;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

class LegacyFairySkinConverterTest {

  private static final int TRANSPARENT = 0x00000000;
  private static final int HEAD_COLOR = 0xFF1020F0;
  private static final int ARM_COLOR = 0xFF20F010;
  private static final int LEG_COLOR = 0xFF808080;
  private static final int RIGHT_LEG_BLOCK_COLOR = 0xFF0000F0;
  private static final int LEFT_LEG_BLOCK_COLOR = 0xFFF00000;
  private static final int WING_COLOR = 0x80F0F0A0;

  @Test
  @DisplayName("Should convert a legacy 128x128 fairy skin to the 128x64 slim player layout")
  void testConvertLegacyFairySkin() {
    NativeImage legacyImage = new NativeImage(128, 128, true);
    legacyImage.setPixelRGBA(40, 33, HEAD_COLOR);
    legacyImage.setPixelRGBA(60, 18, ARM_COLOR);
    legacyImage.setPixelRGBA(49, 64, LEG_COLOR);
    legacyImage.setPixelRGBA(52, 46, RIGHT_LEG_BLOCK_COLOR);
    legacyImage.setPixelRGBA(57, 46, LEFT_LEG_BLOCK_COLOR);
    legacyImage.setPixelRGBA(5, 10, WING_COLOR);

    NativeImage convertedImage = LegacyFairySkinConverter.convertLegacyLayout(legacyImage);

    assertEquals(128, convertedImage.getWidth());
    assertEquals(64, convertedImage.getHeight());
    assertEquals(HEAD_COLOR, convertedImage.getPixelRGBA(8, 8));
    assertEquals(ARM_COLOR, convertedImage.getPixelRGBA(44, 20));
    assertEquals(ARM_COLOR, convertedImage.getPixelRGBA(38, 52));
    assertEquals(TRANSPARENT, convertedImage.getPixelRGBA(36, 52));
    assertEquals(LEG_COLOR, convertedImage.getPixelRGBA(5, 25));
    assertEquals(RIGHT_LEG_BLOCK_COLOR, convertedImage.getPixelRGBA(4, 20));
    assertEquals(RIGHT_LEG_BLOCK_COLOR, convertedImage.getPixelRGBA(4, 21));
    assertEquals(LEFT_LEG_BLOCK_COLOR, convertedImage.getPixelRGBA(23, 52));
    assertEquals(TRANSPARENT, convertedImage.getPixelRGBA(20, 52));
    assertEquals(WING_COLOR, convertedImage.getPixelRGBA(69, 10));
    convertedImage.close();
  }

  @Test
  @DisplayName("Should keep a 128x64 fairy skin unchanged")
  void testKeepCurrentFairySkin() {
    NativeImage currentImage = new NativeImage(128, 64, true);
    currentImage.setPixelRGBA(5, 10, HEAD_COLOR);

    NativeImage resultImage = LegacyFairySkinConverter.convertLegacyLayout(currentImage);

    assertSame(currentImage, resultImage);
    assertEquals(HEAD_COLOR, resultImage.getPixelRGBA(5, 10));
    resultImage.close();
  }
}
