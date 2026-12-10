package blake3

class NativeLibrarySuite extends munit.FunSuite {

  test("native library is loaded from the classpath") {
    assert(Blake3.libraryPath.contains("blake3"), Blake3.libraryPath)
    assert(java.nio.file.Files.isRegularFile(java.nio.file.Path.of(Blake3.libraryPath)))
    assert(Blake3.platform.matches("(macos|linux)-(aarch64|x86_64)"), Blake3.platform)
  }
}
