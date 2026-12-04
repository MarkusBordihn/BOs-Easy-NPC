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

package de.markusbordihn.easynpc.data.attack;

import com.mojang.serialization.Codec;
import com.mojang.serialization.codecs.RecordCodecBuilder;
import java.util.Locale;
import java.util.Optional;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.util.Mth;

public record ProjectileData(
    boolean enabled,
    float damage,
    float velocity,
    float inaccuracy,
    ProjectileTrailParticle trailParticle,
    ProjectileImpactEffect impactEffect,
    float explosionPower,
    ProjectileType projectileType,
    ResourceLocation projectileItem,
    int knockback,
    int shotCount,
    Optional<ResourceLocation> hitEffect,
    int hitEffectLevel,
    int hitEffectSeconds) {

  public static final float MINIMUM_DAMAGE = 0.5F;
  public static final float MAXIMUM_DAMAGE = 100.0F;
  public static final float DEFAULT_DAMAGE = 6.0F;
  public static final float MINIMUM_VELOCITY = 0.5F;
  public static final float MAXIMUM_VELOCITY = 5.0F;
  public static final float DEFAULT_VELOCITY = 3.0F;
  public static final float MINIMUM_INACCURACY = 0.0F;
  public static final float MAXIMUM_INACCURACY = 20.0F;
  public static final float DEFAULT_INACCURACY = 2.0F;
  public static final float MINIMUM_EXPLOSION_POWER = 0.0F;
  public static final float MAXIMUM_EXPLOSION_POWER = 6.0F;
  public static final float DEFAULT_EXPLOSION_POWER = 0.0F;
  public static final int MINIMUM_KNOCKBACK = 0;
  public static final int MAXIMUM_KNOCKBACK = 5;
  public static final int DEFAULT_KNOCKBACK = 0;
  public static final int MINIMUM_SHOT_COUNT = 1;
  public static final int MAXIMUM_SHOT_COUNT = 8;
  public static final int DEFAULT_SHOT_COUNT = 1;
  public static final int MINIMUM_HIT_EFFECT_LEVEL = 1;
  public static final int MAXIMUM_HIT_EFFECT_LEVEL = 5;
  public static final int DEFAULT_HIT_EFFECT_LEVEL = 1;
  public static final int MINIMUM_HIT_EFFECT_SECONDS = 1;
  public static final int MAXIMUM_HIT_EFFECT_SECONDS = 60;
  public static final int DEFAULT_HIT_EFFECT_SECONDS = 5;
  public static final ResourceLocation DEFAULT_PROJECTILE_ITEM =
      ResourceLocation.fromNamespaceAndPath("minecraft", "snowball");
  // Old saves store hit effect enum names; all others already equal vanilla effect IDs.
  private static final String LEGACY_NO_HIT_EFFECT = "none";

  public static final ProjectileData DEFAULT =
      new ProjectileData(
          false,
          DEFAULT_DAMAGE,
          DEFAULT_VELOCITY,
          DEFAULT_INACCURACY,
          ProjectileTrailParticle.DEFAULT,
          ProjectileImpactEffect.DEFAULT,
          DEFAULT_EXPLOSION_POWER,
          ProjectileType.DEFAULT,
          DEFAULT_PROJECTILE_ITEM,
          DEFAULT_KNOCKBACK,
          DEFAULT_SHOT_COUNT,
          Optional.empty(),
          DEFAULT_HIT_EFFECT_LEVEL,
          DEFAULT_HIT_EFFECT_SECONDS);

  public static final Codec<ProjectileData> CODEC =
      RecordCodecBuilder.create(instance ->
          instance
              .group(
                  Codec.BOOL
                      .optionalFieldOf("Enabled", DEFAULT.enabled())
                      .forGetter(ProjectileData::enabled),
                  Codec.FLOAT
                      .optionalFieldOf("Damage", DEFAULT_DAMAGE)
                      .forGetter(ProjectileData::damage),
                  Codec.FLOAT
                      .optionalFieldOf("Velocity", DEFAULT_VELOCITY)
                      .forGetter(ProjectileData::velocity),
                  Codec.FLOAT
                      .optionalFieldOf("Inaccuracy", DEFAULT_INACCURACY)
                      .forGetter(ProjectileData::inaccuracy),
                  ProjectileTrailParticle.CODEC
                      .optionalFieldOf("TrailParticle", ProjectileTrailParticle.DEFAULT)
                      .forGetter(ProjectileData::trailParticle),
                  ProjectileImpactEffect.CODEC
                      .optionalFieldOf("ImpactEffect", ProjectileImpactEffect.DEFAULT)
                      .forGetter(ProjectileData::impactEffect),
                  Codec.FLOAT
                      .optionalFieldOf("ExplosionPower", DEFAULT_EXPLOSION_POWER)
                      .forGetter(ProjectileData::explosionPower),
                  ProjectileType.CODEC
                      .optionalFieldOf("ProjectileType", ProjectileType.DEFAULT)
                      .forGetter(ProjectileData::projectileType),
                  Codec.STRING
                      .xmap(
                          itemId ->
                              Optional.ofNullable(ResourceLocation.tryParse(itemId))
                                  .orElse(DEFAULT_PROJECTILE_ITEM),
                          ResourceLocation::toString)
                      .optionalFieldOf("ProjectileItem", DEFAULT_PROJECTILE_ITEM)
                      .forGetter(ProjectileData::projectileItem),
                  Codec.INT
                      .optionalFieldOf("Knockback", DEFAULT_KNOCKBACK)
                      .forGetter(ProjectileData::knockback),
                  Codec.INT
                      .optionalFieldOf("ShotCount", DEFAULT_SHOT_COUNT)
                      .forGetter(ProjectileData::shotCount),
                  Codec.STRING
                      .optionalFieldOf("HitEffect")
                      .xmap(
                          hitEffectId -> hitEffectId.flatMap(ProjectileData::parseHitEffect),
                          hitEffect -> hitEffect.map(ResourceLocation::toString))
                      .forGetter(ProjectileData::hitEffect),
                  Codec.INT
                      .optionalFieldOf("HitEffectLevel", DEFAULT_HIT_EFFECT_LEVEL)
                      .forGetter(ProjectileData::hitEffectLevel),
                  Codec.INT
                      .optionalFieldOf("HitEffectSeconds", DEFAULT_HIT_EFFECT_SECONDS)
                      .forGetter(ProjectileData::hitEffectSeconds))
              .apply(instance, ProjectileData::new));

  public ProjectileData {
    damage = clamp(damage, MINIMUM_DAMAGE, MAXIMUM_DAMAGE, DEFAULT_DAMAGE);
    velocity = clamp(velocity, MINIMUM_VELOCITY, MAXIMUM_VELOCITY, DEFAULT_VELOCITY);
    inaccuracy = clamp(inaccuracy, MINIMUM_INACCURACY, MAXIMUM_INACCURACY, DEFAULT_INACCURACY);
    explosionPower =
        clamp(
            explosionPower,
            MINIMUM_EXPLOSION_POWER,
            MAXIMUM_EXPLOSION_POWER,
            DEFAULT_EXPLOSION_POWER);
    trailParticle = trailParticle != null ? trailParticle : ProjectileTrailParticle.DEFAULT;
    impactEffect = impactEffect != null ? impactEffect : ProjectileImpactEffect.DEFAULT;
    projectileType = projectileType != null ? projectileType : ProjectileType.DEFAULT;
    projectileItem = projectileItem != null ? projectileItem : DEFAULT_PROJECTILE_ITEM;
    knockback = Mth.clamp(knockback, MINIMUM_KNOCKBACK, MAXIMUM_KNOCKBACK);
    shotCount = Mth.clamp(shotCount, MINIMUM_SHOT_COUNT, MAXIMUM_SHOT_COUNT);
    hitEffect = hitEffect != null ? hitEffect : Optional.empty();
    hitEffectLevel = Mth.clamp(hitEffectLevel, MINIMUM_HIT_EFFECT_LEVEL, MAXIMUM_HIT_EFFECT_LEVEL);
    hitEffectSeconds =
        Mth.clamp(hitEffectSeconds, MINIMUM_HIT_EFFECT_SECONDS, MAXIMUM_HIT_EFFECT_SECONDS);
  }

  private static float clamp(float value, float minimum, float maximum, float fallback) {
    return Float.isFinite(value) ? Mth.clamp(value, minimum, maximum) : fallback;
  }

  public static Optional<ResourceLocation> parseHitEffect(String hitEffectId) {
    String normalizedHitEffectId = hitEffectId.trim().toLowerCase(Locale.ROOT);
    if (normalizedHitEffectId.isEmpty() || normalizedHitEffectId.equals(LEGACY_NO_HIT_EFFECT)) {
      return Optional.empty();
    }

    return Optional.ofNullable(ResourceLocation.tryParse(normalizedHitEffectId));
  }

  public static ProjectileData fromTag(CompoundTag compoundTag) {
    if (compoundTag == null) {
      return DEFAULT;
    }

    return CODEC.parse(NbtOps.INSTANCE, compoundTag).result().orElse(DEFAULT);
  }

  public ProjectileData withEnabled(boolean enabled) {
    return new ProjectileData(
        enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withDamage(float damage) {
    return new ProjectileData(
        this.enabled,
        damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withVelocity(float velocity) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withInaccuracy(float inaccuracy) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withTrailParticle(ProjectileTrailParticle trailParticle) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withImpactEffect(ProjectileImpactEffect impactEffect) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withExplosionPower(float explosionPower) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withProjectileType(ProjectileType projectileType) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withProjectileItem(ResourceLocation projectileItem) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withKnockback(int knockback) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withShotCount(int shotCount) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withHitEffect(Optional<ResourceLocation> hitEffect) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        hitEffect,
        this.hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withHitEffectLevel(int hitEffectLevel) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        hitEffectLevel,
        this.hitEffectSeconds);
  }

  public ProjectileData withHitEffectSeconds(int hitEffectSeconds) {
    return new ProjectileData(
        this.enabled,
        this.damage,
        this.velocity,
        this.inaccuracy,
        this.trailParticle,
        this.impactEffect,
        this.explosionPower,
        this.projectileType,
        this.projectileItem,
        this.knockback,
        this.shotCount,
        this.hitEffect,
        this.hitEffectLevel,
        hitEffectSeconds);
  }

  public CompoundTag createTag() {
    return CODEC
        .encodeStart(NbtOps.INSTANCE, this)
        .result()
        .filter(CompoundTag.class::isInstance)
        .map(CompoundTag.class::cast)
        .orElseGet(CompoundTag::new);
  }
}
