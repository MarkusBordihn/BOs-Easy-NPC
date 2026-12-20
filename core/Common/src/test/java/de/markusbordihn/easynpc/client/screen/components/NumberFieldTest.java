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

package de.markusbordihn.easynpc.client.screen.components;

import static org.junit.jupiter.api.Assertions.assertEquals;

import net.minecraft.SharedConstants;
import net.minecraft.server.Bootstrap;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

class NumberFieldTest {

  @BeforeAll
  static void bootstrap() {
    SharedConstants.tryDetectVersion();
    Bootstrap.bootStrap();
  }

  private static void assertRetyped(TextField textField, String text) {
    while (!textField.getValue().isEmpty()) {
      int length = textField.getValue().length();
      textField.deleteChars(-1);
      assertEquals(length - 1, textField.getValue().length(), "A character cannot be deleted");
    }
    for (char character : text.toCharArray()) {
      textField.insertText(String.valueOf(character));
    }
    assertEquals(text, textField.getValue());
  }

  @Test
  @DisplayName("A degree can be cleared and typed again")
  void degreeCanBeRetyped() {
    TextField textField = new DegreeNumberField(null, 0, 0, 60, 14, 180);
    assertRetyped(textField, "90");
    assertRetyped(textField, "-45.5");

    assertRetyped(textField, "18");
    textField.insertText("1");
    assertEquals("18", textField.getValue(), "A degree above 180 must be rejected");
  }

  @Test
  @DisplayName("A position can be cleared and typed again")
  void positionCanBeRetyped() {
    assertRetyped(new PositionNumberField(null, 0, 0, 60, 14, 12.5, -24, 24), "-3.5");
  }

  @Test
  @DisplayName("A scale below the minimum can be completed while typing")
  void scaleCanBeRetyped() {
    assertRetyped(new ScaleNumberField(null, 0, 0, 60, 14, 1.5, 0.1, 10), "0.5");
  }

  @Test
  @DisplayName("A positive number can be cleared and typed again")
  void positiveNumberCanBeRetyped() {
    assertRetyped(new PositiveNumberField(null, 0, 0, 60, 16, 4), "32");
  }
}
