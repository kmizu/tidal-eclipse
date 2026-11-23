import Distribution.PackageDescription
import Distribution.Simple
import Distribution.Simple.LocalBuildInfo
import Distribution.Simple.Program
import Distribution.Verbosity (silent)
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath ((</>))
import System.Info (os)
import System.Process (callProcess, readProcess)

-- Compile standard Windows resources with the windres shipped with this GHC.
main :: IO ()
main = defaultMainWithHooks simpleUserHooks { buildHook = build }
  where
    build pkg lbi hooks flags
      | os /= "mingw32" = buildHook simpleUserHooks pkg lbi hooks flags
      | otherwise = do
          (ghc, _) <- requireProgram silent ghcProgram (withPrograms lbi)
          info <- readProcess (programPath ghc) ["--info"] ""
          windres <- maybe (fail "GHC does not provide windres") pure
                         (lookup "windres command" (read info :: [(String,String)]))
          createDirectoryIfMissing True (buildDir lbi)
          obj <- makeAbsolute (buildDir lbi </> "tidal-resources.o")
          callProcess windres ["-I", "assets", "-i", "assets/game.rc", "-o", obj, "-O", "coff"]
          let link exe = exe { buildInfo = (buildInfo exe) { ldOptions = obj : ldOptions (buildInfo exe) } }
          buildHook simpleUserHooks pkg { executables = map link (executables pkg) } lbi hooks flags
