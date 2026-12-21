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
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT
 * OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.client.model.custom;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;

import com.google.common.collect.ImmutableList;
import java.util.List;
import net.minecraft.client.model.geom.ModelPart;
import net.minecraft.world.entity.LivingEntity;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

class FairyModelTest {

  @Test
  @DisplayName("Should have two legs and both wings attached to the body")
  void testBodyLayerHasTwoLegsAndWingsOnTheBody() {
    ModelPart root = FairyModel.createBodyLayer().bakeRoot();
    ModelPart body = root.getChild("body");
    assertAll(
        () -> assertDoesNotThrow(() -> root.getChild("left_leg")),
        () -> assertDoesNotThrow(() -> root.getChild("right_leg")),
        () -> assertEquals(0.5F, body.getChild("left_wing").y),
        () -> assertEquals(2.0F, body.getChild("left_wing").z),
        () -> assertEquals(0.5F, body.getChild("right_wing").y),
        () -> assertEquals(2.0F, body.getChild("right_wing").z));
  }

  @Test
  @DisplayName("Should render the body with the translucent wings after all other parts")
  void testBodyWithWingsRendersLast() {
    FairyModel<LivingEntity> fairyModel =
        new FairyModel<>(FairyModel.createBodyLayer().bakeRoot());
    List<ModelPart> bodyParts = ImmutableList.copyOf(fairyModel.bodyParts());
    assertSame(fairyModel.body, bodyParts.get(bodyParts.size() - 1));
  }
}
