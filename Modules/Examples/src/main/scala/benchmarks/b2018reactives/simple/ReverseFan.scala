package benchmarks.b2018reactives.simple

import benchmarks.b2018reactives.{EngineParam, Step, Workload}
import microbench.{Platform, Platforms}
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.ThreadParams

import java.util.concurrent.TimeUnit

@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Fork(3)
@Threads(4)
@State(Scope.Benchmark)
@Platforms(Array(Platform.JVM), reason = "Scope.Benchmark state depends on Scope.Thread state, which SMH rejects")
class ReverseFan {

  var engine: reactives.default.type = scala.compiletime.uninitialized
  final lazy val stableEngine        = engine
  import stableEngine.*

  var sources: Array[Var[Int]] = scala.compiletime.uninitialized
  var result: Signal[Int]      = scala.compiletime.uninitialized
  var isManual: Boolean        = false

  @Setup
  def setup(step: Step, engineParam: EngineParam, work: Workload): Unit = {
    engine = engineParam.engine
    sources = Array.fill(16)(Var(step.get()))
    val intermediate = sources.map(_.map { v => work.consume(); v + 1 })
    result = Signal.lift(intermediate.toSeq) { values =>
      work.consumeSecondary(); values.sum
    }
    if reactives.SelectedScheduler.candidate.scheduler == reactives.scheduler.LevelbasedVariants.unmanaged then
        isManual = true

  }

  @Benchmark
  def run(step: Step, params: ThreadParams): Unit =
    if isManual then
        synchronized {
          sources(params.getThreadIndex()).set(step.run())
        }
    else sources(params.getThreadIndex()).set(step.run())
}
