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

import com.google.common.collect.ImmutableList;
import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.client.model.EasyNPCModelManager;
import de.markusbordihn.easynpc.client.model.EasyNPCModelManagerAccessor;
import de.markusbordihn.easynpc.data.model.ModelPartType;
import net.minecraft.client.model.PlayerModel;
import net.minecraft.client.model.geom.ModelPart;
import net.minecraft.client.model.geom.PartPose;
import net.minecraft.client.model.geom.builders.CubeDeformation;
import net.minecraft.client.model.geom.builders.CubeListBuilder;
import net.minecraft.client.model.geom.builders.LayerDefinition;
import net.minecraft.client.model.geom.builders.MeshDefinition;
import net.minecraft.client.model.geom.builders.PartDefinition;
import net.minecraft.util.Mth;
import net.minecraft.world.entity.LivingEntity;

public class FairyModel<T extends LivingEntity> extends PlayerModel<T> {

  private final ModelPart leftWing;
  private final ModelPart rightWing;

  public FairyModel(ModelPart modelPart) {
    super(modelPart, true);
    this.leftWing = this.body.getChild("left_wing");
    this.rightWing = this.body.getChild("right_wing");
    if (this instanceof EasyNPCModelManagerAccessor accessor) {
      EasyNPCModelManager modelManager = accessor.easyNPC$getModelManager();
      if (modelManager != null) {
        modelManager
            .defineModelPart(ModelPartType.RIGHT_WING, this.rightWing)
            .defineModelPart(ModelPartType.LEFT_WING, this.leftWing);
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
  protected Iterable<ModelPart> bodyParts() {
    return this.limbsAndOuterLayersBeforeBodyWithTranslucentWings();
  }

  private Iterable<ModelPart> limbsAndOuterLayersBeforeBodyWithTranslucentWings() {
    return ImmutableList.of(
        this.rightArm,
        this.leftArm,
        this.rightLeg,
        this.leftLeg,
        this.hat,
        this.leftPants,
        this.rightPants,
        this.leftSleeve,
        this.rightSleeve,
        this.jacket,
        this.body);
  }

  @Override
  public void setupAnim(
      T entity,
      float limbSwing,
      float limbSwingAmount,
      float ageInTicks,
      float netHeadYaw,
      float headPitch) {
    super.setupAnim(entity, limbSwing, limbSwingAmount, ageInTicks, netHeadYaw, headPitch);
    this.addWingFlapOnTopOfResetOrCustomWingPose(ageInTicks);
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
