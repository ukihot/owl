import Control.Monad (unless)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Distribution.PackageDescription
    ( BuildInfo (..)
    , emptyBuildInfo
    )
import Distribution.Simple
    ( UserHooks (preBuild)
    , defaultMainWithHooks
    , simpleUserHooks
    )
import Distribution.Types.HookedBuildInfo (HookedBuildInfo)
import Distribution.Types.UnqualComponentName (mkUnqualComponentName)
import Distribution.Utils.Path (makeSymbolicPath)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (dropTrailingPathSeparator, (</>))
import System.Info (arch, os)


main :: IO ()
main =
    defaultMainWithHooks
        simpleUserHooks {
            preBuild = \_ _ -> windowsSDKBuildInfo
            }


{- | The C++/WinRT include and library directories for the library's C++
source. Cabal applies build info returned from preBuild to the build.
-}
windowsSDKBuildInfo :: IO HookedBuildInfo
windowsSDKBuildInfo
    | os /= "mingw32" = pure (Nothing, [])
    | otherwise = do
        (cppwinrtInclude, windowsSdkLibraries) <- findWindowsSDK
        let
            sdkBuildInfo =
                emptyBuildInfo {
                    includeDirs = [makeSymbolicPath cppwinrtInclude]
                    , extraLibDirs = [makeSymbolicPath windowsSdkLibraries]
                    }
        -- The test suite compiles the same C++ bridge as the library (it
        -- builds the sources directly to reach internal modules).
        pure (Just sdkBuildInfo, [(mkUnqualComponentName "hasskey-test", sdkBuildInfo)])


findWindowsSDK :: IO (FilePath, FilePath)
findWindowsSDK = do
    configuredSdkRoot <- lookupEnv "WindowsSdkDir"
    programFilesX86 <- lookupEnv "ProgramFiles(x86)"
    let
        sdkRoot =
            dropTrailingPathSeparator
                ( fromMaybe
                    (fromMaybe "C:\\Program Files (x86)" programFilesX86 </> "Windows Kits\\10")
                    configuredSdkRoot
                )
        includeRoot = sdkRoot </> "Include"
        librariesRoot = sdkRoot </> "Lib"
    includeRootExists <- doesDirectoryExist includeRoot
    unless includeRootExists $
        fail
            ( "Windows BLE support requires the Windows SDK headers. "
                <> "Install the Windows 10/11 SDK or set WindowsSdkDir."
            )
    versions <- reverse . sort <$> listDirectory includeRoot
    selectedVersion <- findVersion includeRoot versions
    let
        cppwinrtInclude =
            includeRoot </> selectedVersion </> "cppwinrt"
        librariesVersionRoot = librariesRoot </> selectedVersion </> "um"
    cppwinrtHeadersExist <-
        doesFileExist
            ( cppwinrtInclude
                </> "winrt"
                </> "Windows.Devices.Bluetooth.Advertisement.h"
            )
    unless cppwinrtHeadersExist $
        fail
            ( "The selected Windows SDK is missing C++/WinRT Bluetooth headers: "
                <> cppwinrtInclude
            )
    architectureDirectory <- case arch of
        "x86_64" -> pure "x64"
        "i386" -> pure "x86"
        "aarch64" -> pure "arm64"
        other ->
            fail
                ( "Unsupported Windows architecture for BLE support: "
                    <> other
                )
    let
        windowsSdkLibraries =
            librariesVersionRoot </> architectureDirectory
        windowsAppLibrary = windowsSdkLibraries </> "WindowsApp.lib"
    windowsAppLibraryExists <- doesFileExist windowsAppLibrary
    unless windowsAppLibraryExists $
        fail
            ( "The selected Windows SDK is missing WindowsApp.lib: "
                <> windowsSdkLibraries
            )
    pure (cppwinrtInclude, windowsSdkLibraries)


findVersion :: FilePath -> [FilePath] -> IO FilePath
findVersion _ [] =
    fail "No Windows SDK version with C++/WinRT headers was found."
findVersion includeRoot (version : versions) = do
    let
        header =
            includeRoot
                </> version
                </> "cppwinrt"
                </> "winrt"
                </> "Windows.Devices.Bluetooth.Advertisement.h"
    headerExists <- doesFileExist header
    if headerExists
        then pure version
        else findVersion includeRoot versions
