// Build-time support for the BLAKE3 module: download + checksum + extract the upstream release, then compile it into a
// shared library for the host platform. Kept in project/ so that the helpers can be used from build.sbt.

import java.io.File
import java.net.URI
import java.nio.file.{Files, StandardCopyOption}
import java.security.MessageDigest

import sbt.io.IO
import sbt.io.syntax.*

/** Downloading and unpacking the pinned upstream BLAKE3 release. */
object Blake3Sources {

  def sha256(file: File): String = {
    val md = MessageDigest.getInstance("SHA-256")
    val in = Files.newInputStream(file.toPath)
    try {
      val buf = new Array[Byte](64 * 1024)
      var n   = in.read(buf)
      while n > 0 do {
        md.update(buf, 0, n)
        n = in.read(buf)
      }
    } finally in.close()
    md.digest().map(b => f"${b & 0xff}%02x").mkString
  }

  /** Downloads `url` to `dest` unless an intact copy is already there. */
  def download(url: String, dest: File, expectedSha256: String, log: sbt.util.Logger): File = {
    if dest.isFile && sha256(dest) == expectedSha256 then {
      log.debug(s"[blake3] using cached ${dest.getName} (sha256 ok)")
      return dest
    }
    IO.createDirectory(dest.getParentFile)
    log.info(s"[blake3] downloading $url")
    val part = new File(dest.getPath + ".part")
    val in   = URI.create(url).toURL.openStream()
    try Files.copy(in, part.toPath, StandardCopyOption.REPLACE_EXISTING)
    finally in.close()

    val actual = sha256(part)
    if actual != expectedSha256 then {
      part.delete()
      sys.error(s"[blake3] checksum mismatch for $url\n  expected: $expectedSha256\n  actual:   $actual")
    }
    Files.move(part.toPath, dest.toPath, StandardCopyOption.REPLACE_EXISTING)
    dest
  }

  /** Extracts a .tar.gz into `into` and returns the archive's top-level directory. */
  def extract(archive: File, into: File, rootDirName: String, log: sbt.util.Logger): File = {
    val root = into / rootDirName
    if (root / "c" / "blake3.c").isFile then {
      log.debug(s"[blake3] using already extracted sources in $root")
      return root
    }
    IO.createDirectory(into)
    log.info(s"[blake3] extracting ${archive.getName}")
    val rc = scala.sys.process
      .Process(Seq("tar", "-xzf", archive.getPath, "-C", into.getPath))
      .!(scala.sys.process.ProcessLogger(l => log.debug(l)))
    if rc != 0 then sys.error(s"[blake3] tar failed with exit code $rc")
    if !(root / "c" / "blake3.c").isFile then
        sys.error(s"[blake3] unexpected archive layout: no c/blake3.c under $root")
    root
  }
}

/** Platform detection, mirroring the SIMD choices of upstream c/CMakeLists.txt. */
object Blake3Target {

  val coreSources = Seq("blake3.c", "blake3_dispatch.c", "blake3_portable.c")

  /** Hand written amd64 assembly; the "unix" flavour is used by both Linux (GCC/Clang) and macOS (Clang). */
  val amd64AsmSources = Seq(
    "blake3_sse2_x86-64_unix.S",
    "blake3_sse41_x86-64_unix.S",
    "blake3_avx2_x86-64_unix.S",
    "blake3_avx512_x86-64_unix.S",
  )

  val neonSources = Seq("blake3_neon.c")
  val neonDefines = Seq("BLAKE3_USE_NEON=1")

  val portableDefines =
    Seq("BLAKE3_NO_SSE2", "BLAKE3_NO_SSE41", "BLAKE3_NO_AVX2", "BLAKE3_NO_AVX512", "BLAKE3_USE_NEON=0")

  def isMac(os: String): Boolean = {
    val o = os.toLowerCase
    o == "macos" || o == "mac" || o == "darwin" || o == "mac os x"
  }

  def isLinux(os: String): Boolean = os.toLowerCase.startsWith("linux")

  def isAmd64(arch: String): Boolean = {
    val a = arch.toLowerCase
    a == "x86_64" || a == "amd64" || a == "x64"
  }

  def isArm64(arch: String): Boolean = {
    val a = arch.toLowerCase
    a == "aarch64" || a == "arm64" || a == "armv8" || a == "armv8a"
  }

  def osName(os: String): String =
    if isMac(os) then "macos" else if isLinux(os) then "linux" else os.toLowerCase.replace(' ', '-')

  def archName(arch: String): String =
    if isAmd64(arch) then "x86_64" else if isArm64(arch) then "aarch64" else arch.toLowerCase

  def platform(os: String, arch: String): String = s"${osName(os)}-${archName(arch)}"

  def hostOs: String = {
    val n = System.getProperty("os.name", "").toLowerCase
    if n.contains("mac") || n.contains("darwin") then "macos"
    else if n.contains("linux") then "linux" else n.replace(' ', '-')
  }

  def hostArch: String = System.getProperty("os.arch", "").toLowerCase

  /** libblake3.dylib on macOS, libblake3.so on Linux. */
  def libraryFileName: String = System.mapLibraryName("blake3")
}

/** One C compiler invocation, compiling a single translation unit. */
final case class Blake3Unit(source: File, objectFile: File, flags: Seq[String], defines: Seq[String]) {
  def command(cc: String): Seq[String] = {
    val lang = if source.getName.endsWith(".c") then Seq("-std=c99") else Seq.empty
    Seq(cc) ++ flags ++ lang ++ defines.map("-D" + _) ++ Seq("-c", source.getPath, "-o", objectFile.getPath)
  }
}

/** Compiles and links the BLAKE3 C library (upstream sources plus our one-shot shim). */
final case class Blake3Compile(
    platform: String,
    output: File,
    units: Seq[Blake3Unit],
    linkFlags: Seq[String],
    compiler: String,
    log: sbt.util.Logger,
) {
  private def run(cmd: Seq[String], cwd: File): Unit = {
    log.debug("[blake3] " + cmd.mkString(" "))
    val out = new scala.collection.mutable.ListBuffer[String]
    val rc  = scala.sys.process.Process(cmd, cwd).!(scala.sys.process.ProcessLogger(l => out += l))
    if rc != 0 then sys.error(s"[blake3] command failed (exit $rc): ${cmd.mkString(" ")}\n${out.mkString("\n")}")
    out.foreach(l => log.debug(l))
  }

  def build(): File = {
    IO.createDirectory(output.getParentFile)
    units.foreach(u => IO.createDirectory(u.objectFile.getParentFile))
    log.info(s"[blake3] compiling $platform -> ${output.getName} (${units.size} units)")
    units.foreach(u => run(u.command(compiler), u.source.getParentFile))
    run(
      Seq(compiler) ++ linkFlags ++ Seq("-o", output.getPath) ++ units.map(_.objectFile.getPath),
      output.getParentFile
    )
    log.info(s"[blake3] built ${output.getPath}")
    output
  }
}

/** Entry point used by build.sbt: fetch, compile (incrementally) and return the library for the host platform. */
object Blake3Native {

  val Version = "1.8.9"
  val Url     = s"https://github.com/BLAKE3-team/BLAKE3/archive/refs/tags/$Version.tar.gz"
  val Sha256  = "e5c4e4cc0cf38530aa34ed9db3579e0bcfb8a130029f724196a7e8ec9be69748"

  def library(
      shimDir: File,
      workDir: File,
      cacheDir: File,
      compiler: String,
      extraCFlags: Seq[String],
      log: sbt.util.Logger,
  ): File = {
    val sourceBase = workDir / "blake3-src"
    val archive    = sourceBase / s"BLAKE3-$Version.tar.gz"
    Blake3Sources.download(Url, archive, Sha256, log)
    val srcRoot = Blake3Sources.extract(archive, sourceBase, s"BLAKE3-$Version", log)
    val cSrc    = srcRoot / "c"

    val os     = Blake3Target.hostOs
    val arch   = Blake3Target.hostArch
    val shim   = shimDir / "blake3_shim.c"
    val outDir = workDir / "native" / Blake3Target.platform(os, arch)
    val objDir = outDir / "obj"

    if !Blake3Target.isMac(os) && !Blake3Target.isLinux(os) then
        sys.error(s"[blake3] unsupported OS '$os': only macOS and Linux are supported")

    val (simdSources, simdDefines, simdDesc) =
      if Blake3Target.isAmd64(arch) then (Blake3Target.amd64AsmSources, Seq.empty[String], "amd64 assembly")
      else if Blake3Target.isArm64(arch) then (Blake3Target.neonSources, Blake3Target.neonDefines, "NEON intrinsics")
      else {
        log.warn(s"[blake3] no SIMD implementation for '$arch', using portable C")
        (Seq.empty[String], Blake3Target.portableDefines, "portable C")
      }

    val sources = (Blake3Target.coreSources ++ simdSources).map(cSrc / _) :+ shim
    sources.find(!_.isFile).foreach(f => sys.error(s"[blake3] missing C source $f"))

    // No -fvisibility=hidden: every blake3_* symbol must stay exported.
    val cFlags =
      Seq("-O3", "-fPIC", "-fno-strict-aliasing", "-fno-common", "-I", cSrc.getPath, "-I", shimDir.getPath) ++
      extraCFlags

    // Assembly is preprocessed by the driver and needs no C flags.
    val units = sources.map { s =>
      val obj   = objDir / (s.getName.replaceAll("\\.(c|S)$", "") + ".o")
      val flags = if s.getName.endsWith(".S") then Seq("-fPIC") else cFlags
      Blake3Unit(s, obj, flags, simdDefines)
    }

    val linkFlags =
      if Blake3Target.isMac(os) then Seq("-dynamiclib", "-fPIC") else Seq("-shared", "-fPIC", "-Wl,-z,noexecstack")

    val platform = Blake3Target.platform(os, arch)
    val compile  = Blake3Compile(platform, outDir / Blake3Target.libraryFileName, units, linkFlags, compiler, log)

    // rebuild only when a source or a flag changes
    val stamp = outDir / "build-args.txt"
    IO.write(stamp, (linkFlags ++ units.flatMap(u => u.source.getName +: u.flags ++: u.defines)).mkString("\n"))
    val cached = sbt.util.FileFunction.cached(
      cacheDir / s"blake3-$platform",
      sbt.util.FilesInfo.hash,
      sbt.util.FilesInfo.exists,
    ) { (inputs: Set[File]) => if inputs.isEmpty then Set.empty else Set(compile.build()) }

    cached(units.map(_.source).toSet + stamp).headOption.getOrElse(compile.output)
  }
}
