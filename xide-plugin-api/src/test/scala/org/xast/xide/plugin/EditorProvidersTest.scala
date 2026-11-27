package org.xast.xide.plugin

import java.nio.file.Path

class EditorProvidersTest extends munit.FunSuite:

   private val file = Path.of("/work/level.gltf")

   private val none = FixedProvider(_ => Claim.No)
   private val preview = FixedProvider(_ => Claim.Preview)
   private val edit = FixedProvider(_ => Claim.Edit)
   private val broken = FixedProvider(_ => throw IllegalStateException("broken"))

   test("the strongest claim wins"):
      assertEquals(EditorProviders.choose(List(none, preview, edit), file), Some(edit))
      assertEquals(EditorProviders.choose(List(preview, none), file), Some(preview))

   test("the first of equal claims wins"):
      val other = FixedProvider(_ => Claim.Edit)
      assertEquals(EditorProviders.choose(List(edit, other), file), Some(edit))

   test("nobody or a broken provider"):
      assertEquals(EditorProviders.choose(Nil, file), None)
      assertEquals(EditorProviders.choose(List(none, broken), file), None)
      assertEquals(EditorProviders.choose(List(broken, preview), file), Some(preview))
