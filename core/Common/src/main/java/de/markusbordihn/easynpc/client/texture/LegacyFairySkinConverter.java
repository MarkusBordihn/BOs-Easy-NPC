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

import com.mojang.blaze3d.platform.NativeImage;
import de.markusbordihn.easynpc.Constants;
import java.util.stream.IntStream;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public final class LegacyFairySkinConverter {

  private static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final String LOG_PREFIX = "[Legacy Fairy Skin Converter]";

  private static final int LEGACY_WIDTH = 128;
  private static final int LEGACY_HEIGHT = 128;
  private static final int CONVERTED_WIDTH = 128;
  private static final int CONVERTED_HEIGHT = 64;

  private static final Box LEGACY_HEAD = new Box(32, 25, 8, 8, 8);
  private static final Box LEGACY_HEAD_OVERLAY = new Box(0, 25, 8, 8, 8);
  private static final Box LEGACY_BODY = new Box(24, 41, 8, 12, 4);
  private static final Box LEGACY_BODY_OVERLAY = new Box(0, 41, 8, 15, 4);
  private static final Box LEGACY_ARM = new Box(56, 14, 3, 12, 4);
  private static final Box LEGACY_RIGHT_SLEEVE = new Box(0, 60, 3, 8, 4);
  private static final Box LEGACY_LEFT_SLEEVE = new Box(20, 57, 3, 8, 4);
  private static final Box LEGACY_LEG = new Box(44, 55, 4, 12, 4);
  private static final Box LEGACY_LEG_BLOCK = new Box(48, 41, 6, 10, 4);
  private static final Box LEGACY_SKIRT = new Box(42, 0, 6, 10, 4);
  private static final Box LEGACY_WING = new Box(0, 0, 20, 24, 1);

  private static final Box HEAD = new Box(0, 0, 8, 8, 8);
  private static final Box HAT = new Box(32, 0, 8, 8, 8);
  private static final Box BODY = new Box(16, 16, 8, 12, 4);
  private static final Box JACKET = new Box(16, 32, 8, 12, 4);
  private static final Box RIGHT_ARM = new Box(40, 16, 3, 12, 4);
  private static final Box RIGHT_SLEEVE = new Box(40, 32, 3, 12, 4);
  private static final Box LEFT_ARM = new Box(32, 48, 3, 12, 4);
  private static final Box LEFT_SLEEVE = new Box(48, 48, 3, 12, 4);
  private static final Box RIGHT_LEG = new Box(0, 16, 4, 12, 4);
  private static final Box RIGHT_PANTS = new Box(0, 32, 4, 12, 4);
  private static final Box LEFT_LEG = new Box(16, 48, 4, 12, 4);
  private static final Box LEFT_PANTS = new Box(0, 48, 4, 12, 4);
  private static final Box WING = new Box(64, 0, 20, 24, 1);

  private static final int[] RIGHT_HALF_COLUMNS = {0, 1, 1, 2};
  private static final int[] LEFT_HALF_COLUMNS = {3, 4, 4, 5};
  private static final int[] LEG_ROWS = {1, 1, 2, 3, 4, 4, 5, 6, 7, 7, 8, 9};
  private static final int[] UPPER_BODY_OVERLAY_ROWS = sequence(12);
  private static final int[] SLEEVE_ROWS = sequence(8);
  private static final int[] DRESS_HEM_ROWS = {12, 13, 14};
  private static final int[] DRESS_RIGHT_HALF_COLUMNS = {0, 1, 2, 3};
  private static final int[] DRESS_LEFT_HALF_COLUMNS = {4, 5, 6, 7};

  private LegacyFairySkinConverter() {}

  private static boolean isLegacyLayout(NativeImage nativeImage) {
    return nativeImage.getWidth() == LEGACY_WIDTH && nativeImage.getHeight() == LEGACY_HEIGHT;
  }

  public static NativeImage convertLegacyLayout(NativeImage legacyImage) {
    if (!isLegacyLayout(legacyImage)) {
      return legacyImage;
    }

    log.info(
        "{} Converting legacy fairy skin {} from 128x128 to the 128x64 slim player layout ...",
        LOG_PREFIX,
        legacyImage);
    NativeImage convertedImage = new NativeImage(CONVERTED_WIDTH, CONVERTED_HEIGHT, true);
    copyBox(legacyImage, LEGACY_HEAD, convertedImage, HEAD);
    copyBox(legacyImage, LEGACY_HEAD_OVERLAY, convertedImage, HAT);
    copyBox(legacyImage, LEGACY_BODY, convertedImage, BODY);
    copyBoxWithoutBottom(
        legacyImage, LEGACY_BODY_OVERLAY, convertedImage, JACKET, UPPER_BODY_OVERLAY_ROWS);
    copyBox(legacyImage, LEGACY_ARM, convertedImage, RIGHT_ARM);
    copyMirroredBox(legacyImage, LEGACY_ARM, convertedImage, LEFT_ARM);
    copyBoxWithoutBottom(
        legacyImage, LEGACY_RIGHT_SLEEVE, convertedImage, RIGHT_SLEEVE, SLEEVE_ROWS);
    copyBoxWithoutBottom(legacyImage, LEGACY_LEFT_SLEEVE, convertedImage, LEFT_SLEEVE, SLEEVE_ROWS);

    copyBox(legacyImage, LEGACY_LEG, convertedImage, RIGHT_LEG);
    splitLegBlock(legacyImage, LEGACY_LEG_BLOCK, convertedImage, RIGHT_LEG, LEFT_LEG, true);
    splitLegBlock(legacyImage, LEGACY_SKIRT, convertedImage, RIGHT_PANTS, LEFT_PANTS, false);
    copyDressHem(legacyImage, convertedImage);

    copyBox(legacyImage, LEGACY_WING, convertedImage, WING);
    legacyImage.close();
    return convertedImage;
  }

  private static void copyBox(NativeImage source, Box sourceBox, NativeImage target, Box targetBox) {
    for (BoxFace boxFace : BoxFace.values()) {
      Face sourceFace = sourceBox.face(boxFace);
      copyFace(
          source,
          sourceFace,
          target,
          targetBox.face(boxFace),
          sequence(sourceFace.width()),
          sequence(sourceFace.height()),
          false);
    }
  }

  private static void copyBoxWithoutBottom(
      NativeImage source, Box sourceBox, NativeImage target, Box targetBox, int[] sideRows) {
    for (BoxFace boxFace : BoxFace.values()) {
      if (boxFace == BoxFace.BOTTOM) {
        continue;
      }

      Face sourceFace = sourceBox.face(boxFace);
      int[] rows = boxFace == BoxFace.TOP ? sequence(sourceFace.height()) : sideRows;
      copyFace(
          source,
          sourceFace,
          target,
          targetBox.face(boxFace),
          sequence(sourceFace.width()),
          rows,
          false);
    }
  }

  private static void copyMirroredBox(
      NativeImage source, Box sourceBox, NativeImage target, Box targetBox) {
    for (BoxFace boxFace : BoxFace.values()) {
      Face sourceFace = sourceBox.face(boxFace);
      copyFace(
          source,
          sourceFace,
          target,
          targetBox.face(boxFace.mirrored()),
          reversed(sequence(sourceFace.width())),
          sequence(sourceFace.height()),
          false);
    }
  }

  private static void splitLegBlock(
      NativeImage source,
      Box legBlock,
      NativeImage target,
      Box rightLeg,
      Box leftLeg,
      boolean keepExistingWhenTransparent) {
    int[] sideColumns = sequence(legBlock.right().width());
    copyFace(
        source,
        legBlock.right(),
        target,
        rightLeg.right(),
        sideColumns,
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.right(),
        target,
        rightLeg.left(),
        reversed(sideColumns),
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.front(),
        target,
        rightLeg.front(),
        RIGHT_HALF_COLUMNS,
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.back(),
        target,
        rightLeg.back(),
        LEFT_HALF_COLUMNS,
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.left(),
        target,
        leftLeg.left(),
        sideColumns,
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.left(),
        target,
        leftLeg.right(),
        reversed(sideColumns),
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.front(),
        target,
        leftLeg.front(),
        LEFT_HALF_COLUMNS,
        LEG_ROWS,
        keepExistingWhenTransparent);
    copyFace(
        source,
        legBlock.back(),
        target,
        leftLeg.back(),
        RIGHT_HALF_COLUMNS,
        LEG_ROWS,
        keepExistingWhenTransparent);
    for (BoxFace boxFace : new BoxFace[] {BoxFace.TOP, BoxFace.BOTTOM}) {
      Face sourceFace = legBlock.face(boxFace);
      int[] rows = sequence(sourceFace.height());
      copyFace(
          source,
          sourceFace,
          target,
          rightLeg.face(boxFace),
          RIGHT_HALF_COLUMNS,
          rows,
          keepExistingWhenTransparent);
      copyFace(
          source,
          sourceFace,
          target,
          leftLeg.face(boxFace),
          LEFT_HALF_COLUMNS,
          rows,
          keepExistingWhenTransparent);
    }
  }

  private static void copyDressHem(NativeImage source, NativeImage target) {
    Box overlay = LEGACY_BODY_OVERLAY;
    int[] sideColumns = sequence(overlay.right().width());
    copyFace(
        source, overlay.right(), target, RIGHT_PANTS.right(), sideColumns, DRESS_HEM_ROWS, true);
    copyFace(source, overlay.left(), target, LEFT_PANTS.left(), sideColumns, DRESS_HEM_ROWS, true);
    copyFace(
        source,
        overlay.front(),
        target,
        RIGHT_PANTS.front(),
        DRESS_RIGHT_HALF_COLUMNS,
        DRESS_HEM_ROWS,
        true);
    copyFace(
        source,
        overlay.front(),
        target,
        LEFT_PANTS.front(),
        DRESS_LEFT_HALF_COLUMNS,
        DRESS_HEM_ROWS,
        true);
    copyFace(
        source,
        overlay.back(),
        target,
        LEFT_PANTS.back(),
        DRESS_RIGHT_HALF_COLUMNS,
        DRESS_HEM_ROWS,
        true);
    copyFace(
        source,
        overlay.back(),
        target,
        RIGHT_PANTS.back(),
        DRESS_LEFT_HALF_COLUMNS,
        DRESS_HEM_ROWS,
        true);
  }

  private static void copyFace(
      NativeImage source,
      Face sourceFace,
      NativeImage target,
      Face targetFace,
      int[] sourceColumns,
      int[] sourceRows,
      boolean keepExistingWhenTransparent) {
    for (int targetRow = 0; targetRow < sourceRows.length; targetRow++) {
      for (int targetColumn = 0; targetColumn < sourceColumns.length; targetColumn++) {
        int pixel =
            source.getPixelRGBA(
                sourceFace.x() + sourceColumns[targetColumn], sourceFace.y() + sourceRows[targetRow]);
        if (keepExistingWhenTransparent && (pixel >>> 24) == 0) {
          continue;
        }

        target.setPixelRGBA(targetFace.x() + targetColumn, targetFace.y() + targetRow, pixel);
      }
    }
  }

  private static int[] sequence(int length) {
    return IntStream.range(0, length).toArray();
  }

  private static int[] reversed(int[] values) {
    return IntStream.range(0, values.length)
        .map(index -> values[values.length - 1 - index])
        .toArray();
  }

  private enum BoxFace {
    TOP,
    BOTTOM,
    RIGHT,
    FRONT,
    LEFT,
    BACK;

    BoxFace mirrored() {
      return switch (this) {
        case RIGHT -> LEFT;
        case LEFT -> RIGHT;
        default -> this;
      };
    }
  }

  private record Face(int x, int y, int width, int height) {}

  private record Box(int u, int v, int width, int height, int depth) {

    Face face(BoxFace boxFace) {
      return switch (boxFace) {
        case TOP -> this.top();
        case BOTTOM -> this.bottom();
        case RIGHT -> this.right();
        case FRONT -> this.front();
        case LEFT -> this.left();
        case BACK -> this.back();
      };
    }

    Face top() {
      return new Face(this.u + this.depth, this.v, this.width, this.depth);
    }

    Face bottom() {
      return new Face(this.u + this.depth + this.width, this.v, this.width, this.depth);
    }

    Face right() {
      return new Face(this.u, this.v + this.depth, this.depth, this.height);
    }

    Face front() {
      return new Face(this.u + this.depth, this.v + this.depth, this.width, this.height);
    }

    Face left() {
      return new Face(
          this.u + this.depth + this.width, this.v + this.depth, this.depth, this.height);
    }

    Face back() {
      return new Face(
          this.u + this.depth + this.width + this.depth,
          this.v + this.depth,
          this.width,
          this.height);
    }
  }
}
