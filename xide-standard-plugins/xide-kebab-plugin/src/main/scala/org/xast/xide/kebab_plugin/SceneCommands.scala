package org.xast.xide.kebab_plugin

import java.awt.event.KeyEvent.*
import javax.swing.KeyStroke

import scala.jdk.CollectionConverters.*

import org.xast.kebab.embed.KebabSession
import org.xast.kebab.playtest.PathThickness
import org.xast.kebab.render.{GizmoMode, GizmoPivot}
import org.xast.kebab.scene.model.GreyboxShape
import org.xast.kebab.ui.playtest.JumpLimitDialog
import org.xast.kebab.utils.Maybe
import org.xast.xide.plugin.{Command, CommandId, Keys, MenuEntry, Scope, XideHost}

object SceneCommands:

   val menu: List[MenuEntry] = List(
      item("kebab.newScene", "New scene...", Some(Keys.ctrlShift(VK_N)))(_.newScene()),
      MenuEntry.Separator,
      MenuEntry.Submenu("Playtest", List(
         item("kebab.playtest", "Run / stop level", Some(Keys.plain(VK_F5)), _.canPlaytest())(_.togglePlaytest()),
         MenuEntry.Separator,
         check("kebab.pathRays", "Show path rays", None, _.arePathRaysShown())(scene => scene.showPathRays(!scene.arePathRaysShown())),
         item("kebab.clearPathRays", "Clear path rays", None, _.canClearPathRays())(_.clearPathRays()),
         MenuEntry.Submenu("Path thickness", PathThickness.values.toList.map: thickness =>
            check(s"kebab.pathThickness.${thickness.name.toLowerCase}", thickness.label, None, _.pathThickness().isSomeAnd(_ == thickness))(_.setPathThickness(thickness))
         ),
         MenuEntry.Separator,
         check("kebab.reachability", "Show reachability", Some(Keys.plain(VK_F7)), _.isReachabilityShown())(scene => scene.showReachability(!scene.isReachabilityShown())),
         MenuEntry.Submenu("Jump limit", jumpLimits),
      )),
      MenuEntry.Submenu("Add", additions),
      item("kebab.duplicate", "Duplicate", Some(Keys.ctrl(VK_D)))(_.duplicate()),
      item("kebab.editObject", "Edit selected object...", Some(Keys.ctrl(VK_E)))(_.editSelected()),
      item("kebab.openPrefab", "Open prefab", Some(Keys.ctrlAlt(VK_O)))(_.openPrefab()),
      item("kebab.frameSelected", "Frame selected  (F)")(_.frameSelected()),
      MenuEntry.Separator,
      MenuEntry.Submenu("Tools", List(
         tool("kebab.moveTool", "Move  (1)", GizmoMode.TRANSLATE),
         tool("kebab.rotateTool", "Rotate  (2)", GizmoMode.ROTATE),
         tool("kebab.scaleTool", "Scale  (3)", GizmoMode.SCALE),
         MenuEntry.Separator,
         pivot("kebab.pivotIndividual", "Rotate and scale each object individually", GizmoPivot.INDIVIDUAL),
         pivot("kebab.pivotCenter", "Rotate and scale around the selection center", GizmoPivot.SELECTION_CENTER),
      )),
      MenuEntry.Submenu("Blockout", List(
         check("kebab.placementRay", "Placement ray", Some(Keys.ctrlShift(VK_P)), _.isPlacementRayOn())(_.togglePlacementRay()),
         MenuEntry.Separator,
         check("kebab.placeBox", "Place box", None, _.placementShape().isSomeAnd(_ == GreyboxShape.BOX))(_.setPlacementShape(GreyboxShape.BOX)),
         check("kebab.placeSphere", "Place sphere", None, _.placementShape().isSomeAnd(_ == GreyboxShape.SPHERE))(_.setPlacementShape(GreyboxShape.SPHERE)),
         MenuEntry.Separator,
         check("kebab.snapToGrid", "Snap to grid", Some(Keys.ctrlShift(VK_G)), _.isSnapping())(_.toggleSnapping()),
         item("kebab.snapDistance", "Snap distance...")(_.askSnapDistance()),
      )),
      MenuEntry.Submenu("View", List(
         check("kebab.showIcons", "Show icons", None, _.areIconsShown())(scene => scene.showIcons(!scene.areIconsShown())),
         check("kebab.renderNoVolume", "Render No Volume", None, _.isNoVolumeRendered())(scene => scene.renderNoVolume(!scene.isNoVolumeRendered())),
      )),
      MenuEntry.Submenu("Project", List(
         item("kebab.manageArchetypes", "Manage archetypes...", Some(Keys.ctrlShift(VK_A)))(_.manageArchetypes()),
         item("kebab.assetFolders", "Asset folders...")(_.editAssetFolders()),
      )),
   )

   lazy val additions: List[MenuEntry] = List(
      item("kebab.addBox", "Greybox box", Some(Keys.ctrl(VK_B)))(_.addGreybox(GreyboxShape.BOX)),
      item("kebab.addSphere", "Greybox sphere", Some(Keys.ctrlShift(VK_B)))(_.addGreybox(GreyboxShape.SPHERE)),
      item("kebab.addEmpty", "Empty")(_.addEmpty()),
      item("kebab.addPlayerStart", "Player start")(_.addPlayerStart()),
      MenuEntry.Separator,
      item("kebab.addPointLight", "Point light")(_.addPointLight()),
      item("kebab.addDirectionalLight", "Directional light")(_.addDirectionalLight()),
      item("kebab.addSpotLight", "Spot light")(_.addSpotLight()),
   )

   private def jumpLimits: List[MenuEntry] =
      val presets = JumpLimitDialog.PRESETS.asScala.toList.map(_.intValue)

      val none = check("kebab.jumpLimit.none", "No limit", None, _.jumpLimit().isNone)(_.setJumpLimit(Maybe.none()))

      val limited = presets.map: limit =>
         check(s"kebab.jumpLimit.$limit", JumpLimitDialog.jumps(limit), None, _.jumpLimit().isSomeAnd(_ == limit))(_.setJumpLimit(Maybe.some(Integer.valueOf(limit))))

      val custom = check("kebab.jumpLimit.custom", "Custom...", None, _.jumpLimit().isSomeAnd(limit => !presets.contains(limit.intValue)))(_.askJumpLimit())

      none :: limited ::: List(custom)

   private def tool(id: String, title: String, mode: GizmoMode): MenuEntry =
      check(id, title, None, _.gizmoMode().isSomeAnd(_ == mode))(_.setGizmoMode(mode))

   private def pivot(id: String, title: String, pivot: GizmoPivot): MenuEntry =
      check(id, title, None, _.gizmoPivot().isSomeAnd(_ == pivot))(_.setGizmoPivot(pivot))

   private def item(
      id: String,
      title: String,
      keys: Option[KeyStroke] = None,
      available: KebabSession => Boolean = _ => true,
   )(action: KebabSession => Unit): MenuEntry =
      MenuEntry.Item(command(id, title, keys, available, None, action))

   private def check(
      id: String,
      title: String,
      keys: Option[KeyStroke],
      checked: KebabSession => Boolean,
   )(action: KebabSession => Unit): MenuEntry =
      MenuEntry.Item(command(id, title, keys, _ => true, Some(host => scene(host).exists(checked)), action))

   private def command(
      id: String,
      title: String,
      keys: Option[KeyStroke],
      available: KebabSession => Boolean,
      checked: Option[XideHost => Boolean],
      action: KebabSession => Unit,
   ): Command =
      Command(
         id      = CommandId(id),
         title   = title,
         keys    = keys,
         scope   = Scope.Editor,
         enabled = scene(_).exists(available),
         checked = checked,
         run     = scene(_).foreach(action),
      )

   private def scene(host: XideHost): Option[KebabSession] =
      host.activeEditor.map(_.session).collect { case session: SceneSession => session }.flatMap(_.loaded)
