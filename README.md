Projects for defining the Puma standard libraries.

The current release version is recorded in `VERSION.txt`.

## Building the libraries

CMake 3.21 or newer provides Release presets for x64 and ARM64 on all supported
platforms. Use the matching host toolchain: Visual Studio on Windows, Clang and
Make on Linux, or the Xcode command-line tools and Make on macOS. Windows ARM64
builds require the Visual Studio ARM64 C++ tools. Linux requires the C++
standard-library development headers and a matching-architecture toolchain.
Configure, build, and test with the Release preset for your target, for example:

```sh
cmake --preset linux-x64-release
cmake --build --preset linux-x64-release
ctest --preset linux-x64-release
cmake --install out/build/linux-x64-release --prefix "$HOME/Puma"
```

The six Release presets are `win-x64-release`, `win-arm64-release`,
`linux-x64-release`, `linux-arm64-release`, `osx-x64-release`, and
`osx-arm64-release`. Windows presets use a Visual Studio generator and Release
configuration; Linux and macOS builds use Clang and Make. The Windows ARM64
preset selects the ARM64 Visual Studio platform, including when cross-building
from an x64 Windows host. Linux presets use the native toolchain by default;
macOS presets select their target architecture explicitly. Tests require a host
capable of running the selected target.
The existing Visual Studio solution continues to build the Windows libraries.
The install step places static libraries in `lib/<runtime>/Release` and public
headers in `include` beneath the chosen prefix. Link PumaConsole or
PumaFile before PumaType; the consumer must use a compatible C++ ABI and
standard library. All six Release target builds and tests run on native GitHub
Actions runners.

`PumaType::StringIterator` iterates over UTF-8 code points in a `PumaType::String`.
It validates complete sequences and replaces each maximal subpart
of an ill-formed sequence with U+FFFD, following Unicode's recommended
substitution practice. Iteration resumes immediately after the maximal subpart
and does not modify the underlying bytes. `String::Length()` counts the
resulting elements, including replacements.
