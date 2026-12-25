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

import de.markusbordihn.easynpc.Constants;
import java.util.Collection;
import net.minecraft.gametest.framework.GameTestGenerator;
import net.minecraft.gametest.framework.GameTestServer;
import net.minecraft.gametest.framework.TestFunction;
import net.minecraft.world.level.GameRules;
import net.minecraftforge.event.server.ServerStartingEvent;
import net.minecraftforge.eventbus.api.SubscribeEvent;
import net.minecraftforge.fml.ModList;
import net.minecraftforge.fml.common.Mod;
import net.minecraftforge.gametest.GameTestHolder;

@GameTestHolder(Constants.MOD_ID)
@Mod.EventBusSubscriber(modid = Constants.MOD_ID)
public class GameTestRegistration {

  // Vanilla game test servers turn natural spawning off, Forge 1.20.1 uses the default game rules.
  @SubscribeEvent
  public static void disableNaturalSpawning(ServerStartingEvent event) {
    if (event.getServer() instanceof GameTestServer gameTestServer) {
      gameTestServer
          .getGameRules()
          .getRule(GameRules.RULE_DOMOBSPAWNING)
          .set(false, gameTestServer);
    }
  }

  @GameTestGenerator
  public Collection<TestFunction> gameTests() {
    return GameTestFunctions.create(
        Constants.MOD_ID,
        ModList.get()::isLoaded,
        SmokeTest.class,
        BackupTest.class,
        DialogScreenTest.class,
        ModSpawnEggItemTest.class,
        ConditionEvaluationTest.class,
        VillagerVariantTest.class,
        FactionObjectiveTest.class,
        ObjectiveGoalCreationTest.class,
        OutOfCombatGoalTest.class,
        ExecuteAsUserCommandTest.class,
        PresetCommandSecurityTest.class,
        OwnerCommandTest.class,
        ShoulderCommandTest.class,
        ObjectiveCommandTest.class,
        TeleportCommandTest.class,
        AttributeCommandTest.class,
        ModelRootCommandTest.class,
        NameCommandTest.class,
        SkinTest.class,
        NPCLifecycleCommandTest.class,
        MoveEasyNPCItemTest.class,
        VisibilityAttributeTest.class,
        EnvironmentalAttributeTest.class,
        FactionDefenseTest.class,
        MonsterTargetingTest.class,
        ServerMixinTest.class,
        SpawnRandomnessTest.class,
        VanillaMobQuirkTest.class,
        IllagerCrossedArmsTest.class,
        SunBurnTest.class,
        NPCEntityLifecycleTest.class,
        ShoulderTest.class,
        NPCMassLifecycleTest.class,
        NPCStorageWriteTest.class,
        NPCSaveSchedulerTest.class,
        NPCDataIsolationTest.class,
        TradingPersistenceTest.class,
        NpcStateTest.class,
        DialogButtonIdentityTest.class,
        ObjectivePresetTest.class,
        CommandArgumentTypeTest.class,
        NavigationTypeTest.class,
        DistanceActionTest.class,
        IntervalActionAudienceTest.class,
        PresetRoundTripTest.class,
        PresetIdentityTest.class,
        PresetDefaultBaselineTest.class,
        BasePresetTest.class,
        DefaultPresetRoundTripTest.class,
        StoredDataTest.class,
        PresetSpawnTest.class,
        SpawnerBlockEntityTest.class,
        TradingActionTest.class,
        WaitActionTest.class,
        SoundActionTest.class,
        InteractBlockActionTest.class,
        PauseTest.class,
        PlayerIdleTest.class,
        IdleNPCTest.class,
        PacedGoalTest.class,
        ImmovableAttributeTest.class,
        FallbackActionTest.class,
        ConditionalDialogActionTest.class,
        MoveActionTest.class,
        OpacityAttributeTest.class,
        BossBarTest.class,
        InventoryTest.class,
        WaterStateAccessTest.class,
        RenderEntityTypeTest.class,
        ObjectiveApiTest.class,
        AddonDataTest.class,
        AssistOwnerTest.class,
        ProjectileTest.class,
        SmartAttackTest.class,
        EntityTypeTagTest.class,
        InteractionResultTest.class,
        EasyModelEntitiesTest.class);
  }
}
