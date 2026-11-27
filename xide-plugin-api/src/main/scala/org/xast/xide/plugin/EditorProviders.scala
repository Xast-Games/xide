package org.xast.xide.plugin

import java.nio.file.Path

import scala.util.control.NonFatal

import org.xast.xide.core.log.Log

object EditorProviders:

   def choose(providers: List[EditorProvider], file: Path): Option[EditorProvider] =
      providers
         .map(provider => provider -> claim(provider, file))
         .filter((_, claim) => claim != Claim.No)
         .sortBy((_, claim) => -claim.ordinal)
         .headOption
         .map((provider, _) => provider)

   private def claim(provider: EditorProvider, file: Path): Claim =
      try
         provider.claim(file)
      catch
         case NonFatal(e) =>
            Log.error(s"Editor provider ${provider.getClass.getName} failed on `$file`", e)
            Claim.No
