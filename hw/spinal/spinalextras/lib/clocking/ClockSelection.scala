package spinalextras.lib.clocking

import spinal.core.ClockDomain.{ClockFrequency, FixedFrequency}
import spinal.core._
import spinal.lib._
import spinal.lib.bus.misc.AddressMapping
import spinalextras.lib.Config
import spinalextras.lib.blackbox.lattice.lifcl.{DCS, OSCD, OSCDConfig}
import spinalextras.lib.bus.GlobalBus
import _root_.com.fasterxml.jackson.core.JsonParser
import _root_.com.fasterxml.jackson.databind.{DeserializationContext, JsonNode}
import _root_.com.fasterxml.jackson.databind.annotation.JsonDeserialize
import _root_.com.fasterxml.jackson.databind.deser.std.StdDeserializer
import spinalextras.lib.misc.{ClockSpecification, HertzDeserializer}
import spinalextras.lib.soc.DiagramNet

import scala.language.postfixOps

class ClockSelection(outputClocks: Seq[ClockSpecification], bootstrap : Boolean = false, refClockPassthrough : Boolean = true) extends Component {
  val inputClockFrequency = ClockDomain.current.frequency.getValue
  // A clock at the reference's frequency is the reference itself (the pad), unless it is pinned to
  // a PLL output (ClockSelection.pins): then the PLL makes it, a cleaned (and steerable) copy.
  val refIsPinned = ClockSelection.pins.exists { case (_, o) => (o.freq.toDouble - inputClockFrequency.toDouble).abs < 1 }
  val outputClocksRefIdx = if (refClockPassthrough && !refIsPinned) outputClocks.indexWhere(c => c.phaseOffset == 0 && c.freq == inputClockFrequency) else -1
  val refClockIsOutput = outputClocksRefIdx != -1
  val outputClocksWithoutRef = if (outputClocksRefIdx == -1) outputClocks else outputClocks.patch(outputClocksRefIdx, Nil, 1)

  val io = new Bundle {
    val clks = outputClocks.map(_ => out(Bool()))
    val resets = outputClocks.map(_ => out(Bool()))

    val pll_lock = out(Bool())
  }
  noIoPrefix()
  val osc = bootstrap generate OSCD(OSCDConfig.create(ClockSpecification(75 MHz, tolerance = .1)))

  val external_clock_domain = ClockDomain.current

  val reset = ResetCtrl.asyncAssertSyncDeassert(
    input = external_clock_domain.isResetActive,
    clockDomain = external_clock_domain
  )

  /** The PLL output of each of outputClocksWithoutRef, and the clock (an index into it) on each
    * output, in output order (CLKOP first): see ClockSelection.pins. */
  val (pinOf, pinned, pllSpecs) = ClockSelection.place(outputClocksWithoutRef)

  var pll = new ClockingArea(clockDomain = external_clock_domain) {
    val pll = PLLs(ClockSpecification.fromClock(external_clock_domain), pinned.map(pllSpecs(_)))
    assert(pll != null, "Must be able to generate a pll")
  }.pll
  io.pll_lock := pll.lock

  /** The PLL's clock domains in outputClocksWithoutRef's order. */
  val pllClockDomains = outputClocksWithoutRef.indices.map(i => pll.ClockDomains(pinOf(i)))

  val dcs_out = bootstrap generate DCS(osc.hf_clk().get, pllClockDomains.head, pll.lock)

  val pll_count = Counter(128)
  when(io.pll_lock) {
    pll_count.increment()
  } otherwise {
    pll_count.clear()
  }

  val pll_reset = ~io.pll_lock

  val currentClockDomainWithPLLReset = ClockDomain.current.copy(
    config = ClockDomain.current.config.copy(resetKind = SYNC),
    reset = pll_reset
  )

  var clockDomains : Seq[ClockDomain] = pllClockDomains
  if(refClockIsOutput) {
    clockDomains = clockDomains.patch(outputClocksRefIdx, Seq(currentClockDomainWithPLLReset), 0)
  }

  val actualMhzLabels = clockDomains.map(cd => (cd.frequency.getValue.toDouble / 1e6).round.toInt)

  for (out_idx <- outputClocks.indices) {
    val cd = clockDomains(out_idx)

    io.clks(out_idx) := {
      if (out_idx == 0 && bootstrap) dcs_out.readClockWire else cd.readClockWire
    }

    val mhz = (cd.frequency.getValue.toDouble / 1e6)

    var name = f"$mhz%.2f"
    while(name.last == '0' || name.last == '.') {
      name = name.dropRight(1)
    }
    name = name.replace(".", "p") + "mhz"
    io.resets(out_idx) := {
      if(out_idx == 0 && bootstrap) reset else cd.isResetActive
    }.setName(s"rst_sync_${name}", weak = true)

    io.clks(out_idx).setPartialName(s"clk_${name}", weak = true)
    io.resets(out_idx).setPartialName(s"clk_${name}_reset", weak = true)
  }

  def attach_bus[T <: IMasterSlave with Nameable with Bundle](bus : GlobalBus[T], mapping : AddressMapping): Unit = {
    val restore = Component.push(this)
    pll.attach_bus(bus, mapping)
    restore.restore()
  }

  lazy val ClockDomains = clockDomains

  {
    val pllNamed = pll match {
      case n: Nameable => n
      case _ => null
    }
    DiagramNet.capturePll(
      outputClocks,
      clockDomains,
      outputClocksRefIdx,
      inputClockFrequency,
      pllNamed,
      ClockDomain.current.reset != null
    )
  }
}

/** One entry of ClockSelection.pins: a clock's frequency and, optionally, the tolerance the PLL may
  * make it with (a fraction: 0.02 is 2%), in place of the one the design asked for. In yml either
  * "135 MHz" or { freq: 135 MHz, tolerance: 0.02 }. */
@JsonDeserialize(using = classOf[PllOutputDeserializer])
case class PllOutput(freq : HertzNumber, tolerance : Option[Double] = None)

class PllOutputDeserializer extends StdDeserializer[PllOutput](classOf[PllOutput]) {
  override def deserialize(p : JsonParser, ctxt : DeserializationContext) : PllOutput = {
    val node : JsonNode = p.readValueAsTree()
    if (node.isTextual) {
      PllOutput(HertzDeserializer.parse(node.asText()))
    } else {
      assert(node.has("freq"), s"PLL output $node: freq: <n> MHz [tolerance: <fraction>]")
      PllOutput(HertzDeserializer.parse(node.get("freq").asText()),
        if (node.has("tolerance")) Some(node.get("tolerance").asDouble()) else None)
    }
  }
}

object ClockSelection {
  val pinNames = Seq("CLKOP", "CLKOS", "CLKOS2", "CLKOS3", "CLKOS4", "CLKOS5")

  /** The PLL output to put a clock on, by frequency: pin name ("CLKOP" .. "CLKOS5") -> frequency.
    * Read when a ClockSelection is built: set it before the SoC is elaborated (the SoC yml's
    * pllOutputs). Clocks not named take the free outputs in the order asked for; an output left
    * free below a named one gets a copy of the first clock (unused). Without pins every change of
    * a frequency could move the clocks between outputs, and the constraints name the outputs.
    * CLKOP is the PLL's feedback (SEL_FBK DIVA): its phase can't be rotated, so a clock to steer
    * with phase rotation goes elsewhere. A clock at the reference's frequency, named here, is made
    * by the PLL (jitter cleaned, and steered with the others) instead of passed through from the
    * pad. */
  var pins : Seq[(String, PllOutput)] = Seq()

  /** (the output of each clock, the clock on each output, the clocks with the tolerances pins
    * give): see pins. */
  def place(asked : Seq[ClockSpecification]) : (Seq[Int], Seq[Int], Seq[ClockSpecification]) = {
    def same(a : HertzNumber, b : HertzNumber) = (a.toDouble - b.toDouble).abs < 1
    val clocks = asked.map(c => pins.collectFirst {
      case (_, PllOutput(f, Some(tol))) if same(c.freq, f) => c.copy(tolerance = tol)
    }.getOrElse(c))
    val pinOf = Array.fill(clocks.size)(-1)
    for ((name, PllOutput(freq, _)) <- pins) {
      val pin = pinNames.indexOf(name)
      assert(pin >= 0, s"PLL pin $name: one of ${pinNames.mkString(", ")}")
      val idx = clocks.indexWhere(c => same(c.freq, freq))
      assert(idx >= 0, s"PLL pin $name: no PLL clock of ${freq.decomposeString} (asked for: " +
        s"${clocks.map(_.freq.decomposeString).mkString(", ")})")
      assert(pinOf(idx) < 0, s"PLL pin $name: ${freq.decomposeString} already on ${pinNames(pinOf(idx))}")
      assert(!pinOf.contains(pin), s"PLL pin $name named twice")
      pinOf(idx) = pin
    }
    val pinCount = (pinOf :+ (clocks.size - 1)).max + 1
    assert(pinCount <= pinNames.size, s"PLL has ${pinNames.size} outputs, needs $pinCount")
    val free = (0 until pinCount).filterNot(pinOf.contains).iterator
    for (i <- clocks.indices if pinOf(i) < 0) {
      pinOf(i) = free.next()
    }
    // Outputs still free (below a named one) run a copy of the first clock.
    val onPin = (0 until pinCount).map(p => {
      val i = pinOf.indexOf(p)
      if (i >= 0) i else 0
    })
    println("PLL outputs: " + onPin.zipWithIndex.map { case (i, p) =>
      f"${pinNames(p)} ${clocks(i).freq.toDouble / 1e6}%.6g MHz +-${clocks(i).tolerance * 100}%.3g%%" +
        (if (pinOf(i) != p) " (unused)" else "")
    }.mkString(", "))
    (pinOf.toSeq, onPin, clocks)
  }

  def apply(outputClocks: Seq[ClockSpecification], bootstrap : Boolean = false, requirePLL : Boolean = true, refClockPassthrough : Boolean = true
                                                        ) = {
    if(!requirePLL && ClockDomain.current.frequency.getValue == outputClocks.head.freq && outputClocks.size == 1) {
      val reset = ResetCtrl.asyncAssertSyncDeassert(
        input = ClockDomain.current.isResetActive,
        clockDomain = ClockDomain.current
      ).setCompositeName(Component.current, "filteredReset")

      (True, Seq(ClockDomain.current.copy(reset = reset, config = ClockDomain.current.config.copy(resetActiveLevel = HIGH))), null)
    } else {
      ClockUtils.makeActiveHighClock(ClockDomain.current) on {
        val selection = new ClockSelection(outputClocks, bootstrap, refClockPassthrough = refClockPassthrough)

        (selection.io.pll_lock, selection.ClockDomains, selection)
      }
    }
  }
}