# Haskell Game IO Studio on Windows

Extract the entire Windows x64 ZIP and open the `Haskell-Game-IO-Studio` folder.
Double-click the executable for the work you want to open.

- **Gamepads** (`gamepads.exe`) shows the buttons, sticks and triggers for
  four XInput slots. Release all controls after connecting or switching
  windows. See the [controller guide](https://github.com/M-simplifier/haskell-game-io/blob/v0.4.1.0/docs/gamepads.md)
  for the controls in each work.
- **Sunbreak** (`sunbreak.exe`) renders the same hillside with and without
  depth-based lighting. Move the pointer or use the arrow keys to compare
  the two sides. Space shows each view in full. Esc closes the viewer.
- **Tidal Glass: Studio** (`gameio.exe`) opens in flight mode. Fly with WASD
  or the arrow keys, drag to orbit the camera, and press Esc to close.
- **Last Platform** (`last-platform.exe`) plays a 24-second scene at a rainy
  railway terminus. Move the pointer to shift your viewpoint. Press Space to
  pause or resume, H to show the controls, and Esc to close.

The works run on a Windows x64 PC with XInput 1.4, a Vulkan 1.3 driver, dynamic rendering,
and D32 depth support. Play mode also needs Win32 presentation and
surface/swapchain maintenance support (the KHR or EXT variants). Install an
up-to-date driver from your GPU vendor. The driver normally installs the
Windows Vulkan loader. [Khronos Vulkan Loader docs](https://github.com/KhronosGroup/Vulkan-Loader/blob/main/docs/LoaderApplicationInterface.md)

The monitor reads Consolas or Segoe UI from the Windows Fonts folder.
It never sends vibration or saves controller data. No controller is required.

Open PowerShell in the extracted folder. To save both Sunbreak prints,
choose two new filenames. The lit image comes first.

~~~powershell
Start-Process -Wait -FilePath .\sunbreak.exe -ArgumentList 'city.png', 'original.png'
~~~

To check Tidal Glass or save a still, run these commands.

~~~powershell
.\gameio.exe help
.\gameio.exe play --mute
.\gameio.exe check
.\gameio.exe capture --at 10 --out still
~~~

Run Last Platform commands with `Start-Process -Wait` so PowerShell waits for
the windowed executable to write its output.

~~~powershell
Start-Process -Wait -FilePath .\last-platform.exe -ArgumentList 'check', '--out', 'last-platform-check.ndjson'
Start-Process -Wait -FilePath .\last-platform.exe -ArgumentList 'still', '--at', '9', '--out', 'last-platform.png'
~~~

Keep `libgmp-10.dll` beside the executables. The package also includes
`gameio-audio-worker.exe` for consumers of the library's isolated WASAPI API.

## Build the Windows ZIP from source

Use the official GHC 9.14.1 Windows x64 binary distribution, Cabal 3.18.2.0,
PowerShell 7.4 or newer, and `tar.exe` with Zstandard support. From the source
checkout, run the following command. [GHC 9.14.1 downloads](https://downloads.haskell.org/ghc/9.14.1/)

~~~powershell
pwsh -NoProfile -File .\tools\Package.ps1
~~~

The script gets GNU MP 6.3.0 from two pinned MSYS2 archives. For a build without
Internet access, provide the two archives using `-GmpBinaryArchive` and
`-GmpSourceArchive`. The exact filenames, download URLs, and checksums are in
`licenses/windows/gmp-package.json`. `-CabalConfig` accepts an existing
Cabal configuration. The packager writes
`Haskell-Game-IO-Studio-<version>-Windows-x64.zip` and its SHA-256 sidecar to
`.work/package/`, next to the separate release build directory.

The Windows GHC bindist supplies a static GMP implementation in `ghc-internal`.
The release build passes the MSYS2 import library ahead of GHC's static
archives. The packager reads each executable's PE imports and checks that the
GMP function symbols are jumps through the import address table into
`libgmp-10.dll`. It also checks the DLL's Windows imports and copies the
notices for the build plan's Haskell dependency closure. `BUILD-INFO.json`
records that audit, the compiler, the archive checksums, and the source
revision when built from Git. Review a new compiler, DLL, or dependency version
before using it to package a release.

## Replace or rebuild the GNU MP DLL

All four executables use GNU MP 6.3.0 (MSYS2 MINGW64 package revision 2) through
`libgmp-10.dll`, distributed under the GNU Lesser General Public License
version 3 or later. You may modify the library and reverse engineer the
combined work to debug those modifications. The package includes the GNU
GPL and LGPL license texts under `licenses/runtime/`. [GNU MP copying conditions](https://gmplib.org/manual/Copying.html)

Close all three works and any running audio worker. Replace `libgmp-10.dll` beside
the executables with an interface-compatible x64 DLL, then start a work.
Preserve the DLL name and GMP 6.3.0 exports, with 64-bit limbs and zero nail
bits. Restore the original DLL to restore the original runtime.

The ZIP contains the corresponding source in
`sources/mingw-w64-gmp-6.3.0-2.src.tar.zst`. It includes the original upstream
tarball and signature, the MSYS2 patches, and the `PKGBUILD` recipe. Extract it
into a build directory, then open an MSYS2 MSYS shell with `base-devel` and the
GMP signing key available. Run the following from the folder containing
`PKGBUILD`. The `-s` option installs the recipe's build dependencies.
[MSYS2 package build guide](https://www.msys2.org/wiki/Creating-Packages/), [GMP source and signing key](https://gmplib.org/)

~~~bash
MINGW_ARCH=mingw64 makepkg-mingw -s
~~~

Take `mingw64/bin/libgmp-10.dll` from the resulting x64 binary package.

The Game IO code and the three included works use the project's MIT license in
`LICENSE`.
The Haskell libraries and RTS, MinGW-w64 runtime, LLVM compiler runtime and
libffi retain their original terms. The GMP binary's notices also include
the GCC Runtime Library Exception. The Windows ZIP carries these notices and
the game's audio codec notices under `licenses/`. Windows system DLLs and
the GPU driver are supplied by the host.
