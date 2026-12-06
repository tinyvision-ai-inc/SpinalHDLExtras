package spinalextras.lib.time

import com.fasterxml.jackson.annotation.JsonPropertyDescription
import spinal.core._
import spinal.lib._
import spinal.lib.bus.regif.{AccessType, BusIf, RegInst, SymbolName}

import scala.language.postfixOps

/** The yml option: which time base the SoC has, if any. One per SoC, shared by everything that
  * stamps time (video frames, RTP, network packets). */
case class TimeBaseSpecification(
  @JsonPropertyDescription("none, or micros: a 64-bit microsecond clock (POSIX time once firmware sets it), slewed by firmware. ptp is planned.")
  kind: String = "none",
  @JsonPropertyDescription("Register window of the time base.")
  address: Long = TimeBase.defaultAddress,
  @JsonPropertyDescription("A pulse-per-second output (top level port time_pps): toggles on each whole second, low while the clock is not locked.")
  pps: Boolean = false,
  @JsonPropertyDescription("Packet time stamps for PTP: the clock latched when a CPU frame leaves for the network and when the USB controller reports a received one.")
  ptp: Boolean = false
) {
  require(Seq("none", "micros").contains(kind), s"timeBase.kind $kind: none or micros")
  def enabled: Boolean = kind != "none"
  /** Time stamp channels: with ptp, 0 transmit and 1 receive. */
  def stamps: Int = if (ptp) 2 else 0
}

/** The time base's controls, from its registers (see [[TimeBase.attach]]). */
case class TimeCtrl() extends Bundle {
  /** One pulse: a later microsecond (within the next two) adds `step` instead of 1. A step of
    * 1 + d moves the clock by d microseconds: small d slews it, a large one sets it. */
  val stepWrite = Bool()
  val step = UInt(64 bits)
}

/** What users of the time base see, in its clock domain. They stamp an event by latching it
  * (RegNextWhen): a load, no arithmetic. An event from another clock domain is brought into this
  * one as a pulse first; the time itself never crosses clock domains. */
case class TimeNow(with90k: Boolean) extends Bundle {
  /** Microseconds: POSIX time once firmware sets it, else time since reset. */
  val us = UInt(64 bits)
  /** A 90 kHz clock that is never set, so it only moves forward (RTP timestamps). */
  val t90 = with90k generate UInt(32 bits)
  /** The clock's quality as firmware last wrote it, in MISB ST 0603 form: [7] not locked,
    * [6] discontinuity, [5] reverse, [4:0] ones. */
  val status = Bits(8 bits)
}

object TimeBase {
  val defaultAddress = 0xb400c000L
  val windowBytes = 0x100

  /** a + b over several cycles: `chunk` bits a cycle, the carry registered between chunks. The
    * sum is right `chunks(width)` cycles after a and b last changed. No path has more than a
    * `chunk`-bit carry chain, whatever the width. */
  def slowAdd(a: UInt, b: UInt, chunk: Int = 16): UInt = {
    val n = a.getWidth
    var carry: Bool = False
    val parts = (0 until n by chunk).map { lo =>
      val hi = (lo + chunk).min(n) - 1
      val s = RegNext(a(hi downto lo) +^ b(hi downto lo) + carry.asUInt.resize(hi - lo + 1))
      carry = s.msb
      s(hi - lo downto 0)
    }
    Cat(parts).asUInt // Cat: first argument in the low bits
  }
  /** Keep Synplify from retiming every register of `c` (see the class comment). */
  def noRetiming(c: Component): Unit = c.dslBody.walkDeclarations {
    case b: BaseType if b.isReg => b.addAttribute("syn_allow_retiming", 0)
    case _ =>
  }

  def chunks(width: Int, chunk: Int = 16): Int = (width + chunk - 1) / chunk
}

/**
  * The SoC's time base, kind "micros": a 64-bit microsecond clock and, with `with90k`, a 32-bit
  * 90 kHz clock that is never set. Runs in the clock domain it is created in, of `sysHz`.
  *
  * Timing: the clocks change once a microsecond (every sysHz / 1e6 cycles), so each next value is
  * added up during the microsecond before ([[TimeBase.slowAdd]], 16 bits a cycle) and only loaded
  * at the tick: no path is longer than a 16-bit add, at any width and system clock. For that the
  * addend must hold still: a step written to the registers is taken into the addend at mid
  * microsecond and applies at the following tick.
  *
  * Area: one 64-bit adder and no wide multiplexer. The clock only ever loads the sum (a clock
  * enable), and the addend is 1 or the step (a synchronous set / reset and a clock enable). Setting
  * the clock is a step too: firmware reads the time and steps by the difference.
  *
  * Registers ([[attach]]), from the window's base:
  *  +0x00 time_lo: microseconds, low word; reading it latches time_hi and time_90k
  *  +0x04 time_hi: microseconds, high word (latched)
  *  +0x08 time_step_lo: writing it makes a microsecond within the next two add time_step_hi:this
  *        instead of 1
  *  +0x0c time_step_hi
  *  +0x14 time_status: [7:0] the clock's quality (reset 0x9f, not locked)
  *  +0x18 time_90k: the 90 kHz clock (latched), with with90k
  *  +0x1c time_info: [7:0] kind (1 micros), [8] with90k, [9] withPps, [12:10] time stamp
  *        channels, [31:16] system clock in MHz
  *
  * With `withPps`, a pulse-per-second output `pps`: it toggles when the clock reaches the time
  * firmware armed (a whole second), and is low while the status says not locked ([7]):
  *  +0x10 time_pps_at: microseconds, low word, of the next toggle; the write arms it
  *  +0x20 time_pps: [0] armed, [1] the output (before the lock gate)
  * Firmware re-arms it for the next second after each toggle and after setting the clock. A
  * compare on the low word, as a difference, so a step past the armed time still toggles.
  *
  * With `stamps` > 0, time stamp channels (packet time stamps for PTP): each event pulse on
  * `stamp(i)` latches the clock's low word, and nothing more (the rest is firmware's).
  *  +0x28 + 4 i time_stamp{i}: microseconds, low word, at the last event (the high word is the
  *        current one, or one less if the low word has since wrapped)
  * The word only changes on an event, and the clock moves on between two, so firmware sees an
  * event as the word changing.
  *
  * Synplify retiming is kept off the registers here (GlobalBus keeps it off the bus's read data):
  * it moved them back through the 64-bit adders and the read mux, ~600 registers for nothing (the
  * clock only changes once a microsecond and the reads are not timing critical).
  */
class TimeBase(sysHz: Long, with90k: Boolean, withPps: Boolean = false, stamps: Int = 0) extends Component {
  import TimeBase._
  val io = new Bundle {
    val ctrl = in(TimeCtrl())
    val status = in Bits (8 bits)
    val now = out(TimeNow(with90k))
    val ppsAt = withPps generate in(UInt(32 bits))
    val ppsArm = withPps generate in(Bool())
    val ppsArmed = withPps generate out(Bool())
    val ppsLevel = withPps generate out(Bool())
    val pps = withPps generate out(Bool())
    /** Events to stamp: a one-cycle pulse each. */
    val stamp = Vec(in(Bool()), stamps)
  }
  val N = (sysHz / 1000000).toInt
  require(sysHz % 1000000 == 0, "the time base divides its clock to 1 MHz")
  require(N / 2 >= chunks(64) + 2, "the slow adders settle within half a microsecond")

  val div = Reg(UInt(log2Up(N) bits)) init (0)
  val tick = div === N - 1
  val mid = div === N / 2 - 1
  div := Mux(tick, U(0), div + 1)

  val us = Reg(UInt(64 bits)) init (0)
  val stepPending = RegInit(False)
  // The addend: 1, or the step, taken at mid microsecond. It holds from there to the tick, and us
  // only changes at the tick, so the sum has settled long before it is loaded.
  val addend = Reg(UInt(64 bits)) init (1)
  when(tick) {
    addend := 1
  } elsewhen (mid && stepPending) {
    addend := io.ctrl.step
  }
  when(mid) { stepPending := False }
  val next = slowAdd(us, addend)
  when(tick) { us := next }
  // A write wins over the clear above (a write on the clearing cycle is kept for the next round).
  when(io.ctrl.stepWrite) { stepPending := True }

  val t90 = with90k generate new Area {
    val frac = Reg(UInt(7 bits)) init (0) // hundredths of a 90 kHz tick
    val count = Reg(UInt(32 bits)) init (0)
    val next = slowAdd(count, U(1, 32 bits))
    when(tick) {
      val n = frac + 9
      val carry = n >= 100
      frac := Mux(carry, n - 100, n)
      when(carry) { count := next }
    }
  }

  val ppsGen = withPps generate new Area {
    val armed = RegInit(False)
    val level = RegInit(False)
    // us changes once a microsecond, so the compare has the cycles to spare: registered.
    val reached = RegNext((us(31 downto 0) - io.ppsAt).msb === False) init (False)
    val justArmed = RegInit(False) // the cycle after arming, before reached reflects the new time
    justArmed := io.ppsArm
    when(armed && reached && !justArmed) {
      level := !level
      armed := False
    }
    when(io.ppsArm) { armed := True }
    io.ppsArmed := armed
    io.ppsLevel := level
    io.pps := RegNext(level && !io.status(7)) init (False)
  }

  // A load, no arithmetic: the low word as it is on the event's cycle.
  val stampAt = io.stamp.map(e => RegNextWhen(us(31 downto 0), e) init (0))

  noRetiming(this)

  io.now.us := us
  if (with90k) io.now.t90 := t90.count
  io.now.status := io.status

  /** Map the registers at `offset` of `busIf` (see the class comment). Call it from the parent. */
  def attach(busIf: BusIf, offset: BigInt): Unit = {
    def reg(o: Int, n: String) = busIf.newRegAt(offset + o, n)(SymbolName(n))
    val loReg = reg(0x00, "time_lo")
    loReg.field(UInt(32 bits), AccessType.RO, 0, doc = "microseconds, low word; the read latches time_hi and time_90k")(SymbolName("lo")) := io.now.us(31 downto 0)
    val hiSnap = RegNextWhen(io.now.us(63 downto 32), loReg.hitDoRead) init (0)
    hiSnap.addAttribute("syn_allow_retiming", 0)
    reg(0x04, "time_hi").field(UInt(32 bits), AccessType.RO, 0, doc = "microseconds, high word (latched)")(SymbolName("hi")) := hiSnap
    val stepLoReg = reg(0x08, "time_step_lo")
    val stepLo = stepLoReg.field(UInt(32 bits), AccessType.WO, 0, doc = "step, low word: the write makes a microsecond add the step instead of 1")(SymbolName("step_lo"))
    val stepHi = reg(0x0c, "time_step_hi").field(UInt(32 bits), AccessType.WO, 0, doc = "step, high word")(SymbolName("step_hi"))
    io.status := reg(0x14, "time_status").field(Bits(8 bits), AccessType.RW, 0x9f,
      doc = "quality: [7] not locked, [6] discontinuity, [5] reverse, [4:0] ones (MISB ST 0603)")(SymbolName("status"))
    // A write strobe can last the whole bus beat: act once, when it ends and the field holds the data.
    val w = RegNext(stepLoReg.hitDoWrite) init False
    io.ctrl.stepWrite := w && !stepLoReg.hitDoWrite
    io.ctrl.step := stepHi @@ stepLo
    if (with90k) {
      val snap90 = RegNextWhen(io.now.t90, loReg.hitDoRead) init (0)
      snap90.addAttribute("syn_allow_retiming", 0)
      reg(0x18, "time_90k").field(UInt(32 bits), AccessType.RO, 0, doc = "90 kHz clock (latched)")(SymbolName("t90")) := snap90
    }
    val info = reg(0x1c, "time_info")
    info.field(UInt(8 bits), AccessType.RO, 1, doc = "kind: 1 micros")(SymbolName("kind")) := 1
    info.field(Bool(), AccessType.RO, 0, doc = "with the 90 kHz clock")(SymbolName("with90k")) := Bool(with90k)
    info.field(Bool(), AccessType.RO, 0, doc = "with the pulse-per-second output")(SymbolName("withPps")) := Bool(withPps)
    info.field(UInt(3 bits), AccessType.RO, 0, doc = "time stamp channels")(SymbolName("stamps")) := stamps
    info.reserved(3 bits)
    info.field(UInt(16 bits), AccessType.RO, 0, doc = "system clock in MHz")(SymbolName("mhz")) := N
    if (withPps) {
      val atReg = reg(0x10, "time_pps_at")
      io.ppsAt := atReg.field(UInt(32 bits), AccessType.WO, 0, doc = "microseconds, low word, of the next toggle: the write arms it")(SymbolName("at"))
      val aw = RegNext(atReg.hitDoWrite) init False
      io.ppsArm := aw && !atReg.hitDoWrite
      val st = reg(0x20, "time_pps")
      st.field(Bool(), AccessType.RO, 0, doc = "armed")(SymbolName("armed")) := io.ppsArmed
      st.field(Bool(), AccessType.RO, 0, doc = "the output, before the lock gate")(SymbolName("level")) := io.ppsLevel
    }
    for ((at, i) <- stampAt.zipWithIndex) {
      reg(0x28 + 4 * i, s"time_stamp$i").field(UInt(32 bits), AccessType.RO, 0,
        doc = "microseconds, low word, at the last event")(SymbolName("at")) := at
    }
  }
}
