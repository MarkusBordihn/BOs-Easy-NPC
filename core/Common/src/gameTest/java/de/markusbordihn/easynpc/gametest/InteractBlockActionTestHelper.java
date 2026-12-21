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

package de.markusbordihn.easynpc.gametest;

import de.markusbordihn.easynpc.data.action.ActionContext;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataType;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import net.minecraft.core.BlockPos;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.block.LeverBlock;
import net.minecraft.world.level.block.state.properties.AttachFace;
import net.minecraft.world.phys.Vec3;

public class InteractBlockActionTestHelper {

  private static final Vec3 NPC_POSITION = new Vec3(0.5, 2, 1.5);
  private static final BlockPos LEVER_POSITION = new BlockPos(2, 2, 1);

  private InteractBlockActionTestHelper() {}

  public static void assertLeverIsPulledWithAndWithoutHeldItem(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    helper.setBlock(LEVER_POSITION.below(), Blocks.STONE);
    helper.setBlock(
        LEVER_POSITION,
        Blocks.LEVER.defaultBlockState().setValue(LeverBlock.FACE, AttachFace.FLOOR));

    easyNPC.getLivingEntity().setItemInHand(InteractionHand.MAIN_HAND, ItemStack.EMPTY);
    interactWithLever(helper, easyNPC);
    helper.assertBlockProperty(LEVER_POSITION, LeverBlock.POWERED, true);

    easyNPC
        .getLivingEntity()
        .setItemInHand(InteractionHand.MAIN_HAND, new ItemStack(Items.IRON_SWORD));
    interactWithLever(helper, easyNPC);
    helper.assertBlockProperty(LEVER_POSITION, LeverBlock.POWERED, false);
  }

  private static void interactWithLever(GameTestHelper helper, EasyNPC<?> easyNPC) {
    easyNPC
        .getEasyNPCActionHandler()
        .executeAction(
            new ActionDataEntry(ActionDataType.INTERACT_BLOCK)
                .withBlockPos(helper.absolutePos(LEVER_POSITION)),
            ActionContext.EMPTY);
  }
}
