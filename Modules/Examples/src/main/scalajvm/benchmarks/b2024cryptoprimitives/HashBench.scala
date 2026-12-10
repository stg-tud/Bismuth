package benchmarks.b2024cryptoprimitives

import org.bouncycastle.jce.provider.BouncyCastleProvider
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.Blackhole
import pt.kcry.blake3.Blake3 as KcryBlake3

import java.security.*
import java.util.concurrent.TimeUnit
import scala.util.Random

@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(2)
@Warmup(iterations = 1, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@State(Scope.Thread)
class HashBench {
  @Param(Array("32", "100", "1000", "10000", "100000"))
  var messageLengthBytes: Int = scala.compiletime.uninitialized
  @Param(Array("SHA-256", "SHA-512", "SHA3-256", "SHA3-512"))
  var algorithm: String = scala.compiletime.uninitialized
  @Param(Array("BC", "SUN"))
  var provider: String = scala.compiletime.uninitialized

  var testData: Array[Byte]        = scala.compiletime.uninitialized
  var messageDigest: MessageDigest = scala.compiletime.uninitialized

  @Setup
  def setup(): Unit = {
    if Security.getProvider("BC") == null then Security.addProvider(BouncyCastleProvider()): Unit
    testData = Random(42).nextBytes(messageLengthBytes)
    messageDigest = MessageDigest.getInstance(algorithm, provider)
  }

  @Benchmark
  def digest(blackhole: Blackhole): Unit =
    blackhole.consume(messageDigest.digest(testData))
}

/** BLAKE3 is not available in the SUN provider, so it is benchmarked separately: BouncyCastle, the pure Scala
  * implementation `pt.kcry:blake3` and the native C implementation from the `blake3` module (via FFM).
  * All variants produce a 32 byte digest.
  */
@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(2)
@Warmup(iterations = 1, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@State(Scope.Thread)
class Blake3Bench {
  @Param(Array("32", "100", "1000", "10000", "100000"))
  var messageLengthBytes: Int = scala.compiletime.uninitialized

  var testData: Array[Byte]     = scala.compiletime.uninitialized
  var blake3_256: MessageDigest = scala.compiletime.uninitialized

  @Setup
  def setup(): Unit = {
    if Security.getProvider("BC") == null then Security.addProvider(BouncyCastleProvider()): Unit
    testData = Random(42).nextBytes(messageLengthBytes)
    blake3_256 = MessageDigest.getInstance("BLAKE3-256", "BC")
  }

  @Benchmark
  def blake3_256_bc(blackhole: Blackhole): Unit =
    blackhole.consume(blake3_256.digest(testData))

  @Benchmark
  def blake3_256_pure_scala(blackhole: Blackhole): Unit =
    // not `KcryBlake3.hash(testData)`: that overload returns a single byte
    blackhole.consume(KcryBlake3.hash(testData, 32))

  @Benchmark
  def blake3_256_native(blackhole: Blackhole): Unit =
    blackhole.consume(blake3.Blake3.hash(testData))
}
