package benchmarks.b2024cryptoprimitives

import org.bouncycastle.jce.provider.BouncyCastleProvider
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.Blackhole

import java.security.*
import java.security.spec.ECGenParameterSpec
import java.util.concurrent.TimeUnit
import scala.util.Random

@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(2)
@Warmup(iterations = 1, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@State(Scope.Thread)
class SignatureBench {
  @Param(Array("32", "100", "1000", "10000", "100000"))
  var messageLengthBytes: Int = scala.compiletime.uninitialized
  @Param(Array("Ed25519", "P-384", "ML-DSA-44", "ML-DSA-65", "ML-DSA-87"))
  var algorithm: String = scala.compiletime.uninitialized

  /** `JDK` selects SunEC for Ed25519 and P-384, and SUN for ML-DSA; `BC` always selects BouncyCastle. */
  @Param(Array("BC", "JDK"))
  var provider: String = scala.compiletime.uninitialized

  var privateKey: PrivateKey     = scala.compiletime.uninitialized
  var publicKey: PublicKey       = scala.compiletime.uninitialized
  var testData: Array[Byte]      = scala.compiletime.uninitialized
  var testSignature: Array[Byte] = scala.compiletime.uninitialized

  var signature: Signature = scala.compiletime.uninitialized

  @Setup
  def setup(): Unit = {
    if Security.getProvider("BC") == null then Security.addProvider(BouncyCastleProvider()): Unit
    val jdkProvider    = if algorithm.startsWith("ML-DSA") then "SUN" else "SunEC"
    val actualProvider = if provider == "JDK" then jdkProvider else provider

    // P-384 is ECDSA over the secp384r1 curve, whose JCA names differ for key generation and signing.
    val (keyPairAlgorithm, signatureAlgorithm, keyPairSpec) = algorithm match
        case "P-384" => ("EC", "SHA384withECDSA", Some(new ECGenParameterSpec("secp384r1")))
        case other   => (other, other, None)

    val keyPairGenerator = KeyPairGenerator.getInstance(keyPairAlgorithm, actualProvider)
    keyPairSpec.foreach(spec => keyPairGenerator.initialize(spec))
    val keypair = keyPairGenerator.generateKeyPair()
    privateKey = keypair.getPrivate
    publicKey = keypair.getPublic
    testData = Random(42).nextBytes(messageLengthBytes)

    signature = Signature.getInstance(signatureAlgorithm, actualProvider)
    signature.initSign(privateKey)
    signature.update(testData)
    testSignature = signature.sign()
  }

  @Benchmark
  def checkSignature(blackhole: Blackhole): Unit =
      signature.initVerify(publicKey)
      signature.update(testData)
      blackhole.consume(signature.verify(testSignature))

  @Benchmark
  def sign(blackhole: Blackhole): Unit =
      signature.initSign(privateKey)
      signature.update(testData)
      blackhole.consume(signature.sign())
}
