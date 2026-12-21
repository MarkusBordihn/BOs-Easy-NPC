/*
 * Copyright 2021 Markus Bordihn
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

package de.markusbordihn.easynpc.client.model.custom;

import com.mojang.blaze3d.vertex.PoseStack;
import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.client.model.EasyNPCModelManager;
import de.markusbordihn.easynpc.client.model.EasyNPCModelManagerAccessor;
import de.markusbordihn.easynpc.data.model.ModelPartType;
import net.minecraft.client.model.HumanoidModel;
import net.minecraft.client.model.geom.ModelPart;
import net.minecraft.client.model.geom.PartPose;
import net.minecraft.client.model.geom.builders.CubeDeformation;
import net.minecraft.client.model.geom.builders.CubeListBuilder;
import net.minecraft.client.model.geom.builders.LayerDefinition;
import net.minecraft.client.model.geom.builders.MeshDefinition;
import net.minecraft.client.model.geom.builders.PartDefinition;
import net.minecraft.client.model.player.PlayerModel;
import net.minecraft.client.renderer.entity.state.HumanoidRenderState;
import net.minecraft.client.renderer.rendertype.RenderTypes;
import net.minecraft.util.Mth;
import net.minecraft.world.entity.HumanoidArm;

// Minecraft 1.21.9+ draws every entity with an AvatarRenderState through the vanilla player renderer,
// so the player shaped fairy must not extend PlayerModel.
public class FairyModel extends HumanoidModel<HumanoidRenderState> {

  private static final float SLIM_ARM_OFFSET = 0.5F;

  private final ModelPart leftWing;
  private final ModelPart rightWing;

  public FairyModel(ModelPart modelPart) {
    super(modelPart, RenderTypes::entityTranslucent);
    this.leftWing = this.body.getChild("left_wing");
    this.rightWing = this.body.getChild("right_wing");
    if (this instanceof EasyNPCModelManagerAccessor accessor) {
      EasyNPCModelManager modelManager = accessor.easyNPC$getModelManager();
      if (modelManager != null) {
        modelManager
            .defineModelPart(ModelPartType.RIGHT_WING, this.rightWing)
            .defineModelPart(ModelPartType.LEFT_WING, this.leftWing)
            .defineModelPart(ModelPartType.LEFT_SLEEVE, this.leftArm, "left_sleeve")
            .defineModelPart(ModelPartType.RIGHT_SLEEVE, this.rightArm, "right_sleeve")
            .defineModelPart(ModelPartType.LEFT_PANTS, this.leftLeg, "left_pants")
            .defineModelPart(ModelPartType.RIGHT_PANTS, this.rightLeg, "right_pants")
            .defineModelPart(ModelPartType.BODY_JACKET, this.body, "jacket");
      }
    }
  }

  public static LayerDefinition createBodyLayer() {
    MeshDefinition meshDefinition = PlayerModel.createMesh(CubeDeformation.NONE, true);
    PartDefinition body = meshDefinition.getRoot().getChild("body");
    body.addOrReplaceChild(
        "left_wing",
        CubeListBuilder.create()
            .texOffs(64, 0)
            .mirror()
            .addBox(0.0F, -8.0F, 0.0F, 20.0F, 24.0F, 1.0F, CubeDeformation.NONE)
            .mirror(false),
        PartPose.offset(0.0F, 0.5F, 2.0F));
    body.addOrReplaceChild(
        "right_wing",
        CubeListBuilder.create()
            .texOffs(64, 0)
            .addBox(-20.0F, -8.0F, 0.0F, 20.0F, 24.0F, 1.0F, CubeDeformation.NONE),
        PartPose.offset(0.0F, 0.5F, 2.0F));
    return LayerDefinition.create(meshDefinition, 128, 64);
  }

  @Override
  public void setupAnim(HumanoidRenderState renderState) {
    super.setupAnim(renderState);
    this.addWingFlapOnTopOfResetOrCustomWingPose(renderState.ageInTicks);
  }

  @Override
  public void translateToHand(
      HumanoidRenderState renderState, HumanoidArm humanoidArm, PoseStack poseStack) {
    ModelPart arm = this.getArm(humanoidArm);
    float armOffset = humanoidArm == HumanoidArm.RIGHT ? SLIM_ARM_OFFSET : -SLIM_ARM_OFFSET;
    arm.x += armOffset;
    super.translateToHand(renderState, humanoidArm, poseStack);
    arm.x -= armOffset;
  }

  private void addWingFlapOnTopOfResetOrCustomWingPose(float ageInTicks) {
    float wingRotation =
        Constants.MATH_27DEG_TO_RAD
            + Mth.cos(ageInTicks * 20F * Constants.PI_180DEG) * (float) Math.PI * 0.15F;
    this.rightWing.yRot += wingRotation;
    this.leftWing.yRot -= wingRotation;
    this.leftWing.zRot += Constants.MATH_27DEG_TO_RAD_INVERTED;
    this.leftWing.xRot += Constants.MATH_27DEG_TO_RAD;
    this.rightWing.xRot += Constants.MATH_27DEG_TO_RAD;
    this.rightWing.zRot += Constants.MATH_27DEG_TO_RAD;
  }
}
