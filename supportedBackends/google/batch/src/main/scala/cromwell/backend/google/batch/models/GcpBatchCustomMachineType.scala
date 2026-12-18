package cromwell.backend.google.batch.models

import cromwell.backend.google.batch.models.CustomMachineType._
import eu.timepit.refined.api.Refined
import eu.timepit.refined.numeric.Positive
import eu.timepit.refined.refineV
import mouse.all._
import org.slf4j.Logger
import wdl4s.parser.MemoryUnit
import wom.format.MemorySize

import scala.math.{log, pow}

/**
  * Adjusts memory and cpu for custom machine types.
  *
  * For more info see:
  * - https://cloud.google.com/compute/docs/instances/creating-instance-with-custom-machine-type
  * - https://cloud.google.com/compute/docs/instances/creating-instance-with-custom-machine-type#specifications
  * - https://cloud.google.com/compute/docs/instances/creating-instance-with-custom-machine-type#gcloud
  * - https://cloud.google.com/sdk/gcloud/reference/compute/instances/create#--custom-vm-type
  */
trait CustomMachineType {

  /**
    * The machine family name as accepted by the `machineFamily` runtime attribute, e.g. "n2d".
    */
  def family: String

  /**
    * The vm prefix to create this custom machine type.
    */
  def vmTypePrefix: String

  /**
    * Whether this family only supports Hyperdisk block storage (no Persistent Disk, no Local SSD).
    */
  def requiresHyperdisk: Boolean = false

  /**
    * Whether this family supports LOCAL (local SSD) disks.
    */
  def supportsLocalSsd: Boolean = !requiresHyperdisk

  /**
    * Why LOCAL disks are rejected for this family, completing "The <family> machine family ...".
    */
  def localSsdUnsupportedReason: String =
    if (requiresHyperdisk) "only supports Hyperdisk storage, so LOCAL (local SSD) disks cannot be used"
    else "does not support LOCAL (local SSD) disks"

  // Shown in metadata for the `machineFamily` runtime attribute
  override def toString: String = family

  /**
    * The minimum memory per cpu.
    */
  def minMemoryPerCpu: MemorySize

  /**
    * The maximum memory per cpu.
    */
  def maxMemoryPerCpu: MemorySize

  /**
    * The total memory for a custom machine type must be a multiple of this value.
    */
  def memoryFactor: MemorySize

  /**
    * The maximum number of cpus for a custom machine type of this family, if limited.
    */
  def maxCpu: Option[Int] = None

  /**
    * The maximum total memory for a custom machine type of this family, if limited.
    */
  def maxMemory: Option[MemorySize] = None

  /**
    * Describes why the requested memory and cpu cannot fit a custom machine type of this family, if they cannot.
    * Requests over the limits are rejected rather than clamped, since clamping would silently produce an undersized
    * or invalid VM.
    */
  def limitViolation(requestedMemory: MemorySize, requestedCpu: Int Refined Positive): Option[String] = {
    val cpuViolation = maxCpu.collect {
      case max if requestedCpu.value > max =>
        s"The $family machine family supports at most $max cpus, but ${requestedCpu.value} were requested."
    }
    lazy val memoryViolation = maxMemory.collect {
      case max if validateMemory(requestedMemory).bytes > max.bytes =>
        s"The $family machine family supports at most ${max.toMBString} of memory, but ${requestedMemory.toMBString} was requested."
    }
    cpuViolation orElse memoryViolation
  }

  /**
    * Increase the cpu to the next valid amount for this machine type.
    */
  def validateCpu(cpu: Int Refined Positive): Int

  /**
    * Increase the memory to the next valid amount for this machine type.
    */
  def validateMemory(memory: MemorySize): MemorySize

  /**
    * Generates a custom machine type based on the requested memory and cpu
    */
  def machineType(requestedMemory: MemorySize, requestedCpu: Int Refined Positive, jobLogger: Logger): String = {
    limitViolation(requestedMemory, requestedCpu) foreach { message => throw new IllegalArgumentException(message) }

    val memory = requestedMemory |> validateMemory
    val cpu = requestedCpu |> validateCpu

    val memoryPerCpuRatio = memory.bytes / cpu.toDouble

    lazy val adjustedMemory = MemorySize(minMemoryPerCpu.amount * cpu.toDouble, minMemoryPerCpu.unit) |> validateMemory

    lazy val adjustedCpu = refineV[Positive]((memory.bytes / maxMemoryPerCpu.bytes).ceil.toInt) match {
      // If for some reason the above yields 0, keep the cpu value unchanged
      case Left(_) => cpu
      case Right(adjusted) => adjusted |> validateCpu
    }

    val (validCpu, validMemory) =
      if (memoryPerCpuRatio < minMemoryPerCpu.bytes) {
        // If we're under the ratio, top up the memory. Because validMemory will only increase memory (if needed),
        // there's no risk that the call to validMemory will make the ratio invalid
        (cpu, adjustedMemory)
      } else if (memoryPerCpuRatio > maxMemoryPerCpu.bytes) {
        // If we're over the ratio, top up the CPU. Because validCpu will only increase CPU (if needed), there's no risk
        // that the call to validCpu will make the ratio invalid
        (adjustedCpu, memory)
      } else {
        //
        (cpu, memory)
      }
    logAdjustment(requestedCpu.value, validCpu, requestedMemory, validMemory, jobLogger)
    s"${vmTypePrefix}custom-$validCpu-${validMemory.to(MemoryUnit.MB).amount.intValue()}"
  }

  private def logAdjustment(originalCpu: Int,
                            adjustedCpu: Int,
                            originalMemory: MemorySize,
                            adjustedMemory: MemorySize,
                            logger: Logger
  ): Unit = {
    def memoryAdjustmentLog = s"memory was adjusted from ${originalMemory.toMBString} to ${adjustedMemory.toMBString}"

    def cpuAdjustmentLog = s"cpu was adjusted from $originalCpu to $adjustedCpu"

    val messageOption =
      (
        originalCpu == adjustedCpu,
        originalMemory.to(MemoryUnit.MB).amount == adjustedMemory.to(MemoryUnit.MB).amount
      ) match {
        case (true, false) => Option(memoryAdjustmentLog)
        case (false, true) => Option(cpuAdjustmentLog)
        case (false, false) => Option(memoryAdjustmentLog + " and " + cpuAdjustmentLog)
        case _ => None
      }

    messageOption foreach { message => logger.info("To comply with GCE custom machine requirements, " + message) }
  }
}

object CustomMachineType {

  /**
    * Machine families selectable with the `machineFamily` runtime attribute.
    */
  lazy val supportedFamilies: List[CustomMachineType] = List(
    N1CustomMachineType,
    N2CustomMachineType,
    N2DCustomMachineType,
    N4CustomMachineType,
    N4DCustomMachineType,
    E2CustomMachineType
  )

  def fromFamily(family: String): Option[CustomMachineType] =
    supportedFamilies.find(_.family.equalsIgnoreCase(family.trim))

  /**
    * The supported family of a predefined machine type, from its series prefix, e.g. "n4d" for "n4d-standard-8".
    * None for series not in `supportedFamilies` and for legacy N1 custom types such as "custom-4-4096".
    */
  def fromPredefinedMachineType(machineType: String): Option[CustomMachineType] =
    fromFamily(machineType.trim.takeWhile(_ != '-'))

  /**
    * Smallest Hyperdisk Balanced disk GCP allows, in GiB. Smaller disks are rounded up to it.
    * https://cloud.google.com/compute/docs/disks/hyperdisks
    */
  val HyperdiskBalancedMinSizeGb: Int = 4

  /**
    * Valid cpu counts for N2D and N4D: 2, 4, 8, 16, then multiples of 16 up to 96.
    * Counts above 96 are capped at 96; families that must reject them instead set `maxCpu`.
    */
  private[models] def validateAmdCpu(cpu: Int): Int =
    cpu match {
      case cpu if cpu <= 16 => 2 max pow(2, (log(cpu.toDouble) / log(2)).ceil).toInt
      case cpu if cpu > 16 && cpu <= 96 && cpu % 16 == 0 => cpu
      case cpu if cpu > 16 && cpu <= 96 => cpu + 16 - (cpu % 16)
      case _ => 96
    }

  implicit class EnhancedInformation(val information: MemorySize) extends AnyVal {
    def asMultipleOf(factor: MemorySize): MemorySize =
      MemorySize(factor.amount * (information.bytes / factor.bytes).ceil, factor.unit)

    def toMBString: String = information.to(MemoryUnit.MB).toString
  }
}

case object N1CustomMachineType extends CustomMachineType {
  override val family: String = "n1"
  // For now using the legacy empty prefix that implies "n1-"
  override val vmTypePrefix: String = ""
  override val minMemoryPerCpu: MemorySize = MemorySize(0.9, MemoryUnit.GB)
  override val maxMemoryPerCpu: MemorySize = MemorySize(6.5, MemoryUnit.GB)
  override val memoryFactor: MemorySize = MemorySize(256, MemoryUnit.MB)

  override def validateCpu(cpu: Refined[Int, Positive]): Int =
    // Either one cpu, or an even number of cpus
    cpu.value match {
      case 1 => 1
      case cpu => cpu + (cpu % 2)
    }

  override def validateMemory(memory: MemorySize): MemorySize =
    memory.asMultipleOf(memoryFactor)
}

case object N2CustomMachineType extends CustomMachineType {
  override val family: String = "n2"
  override val vmTypePrefix: String = "n2-"
  override val minMemoryPerCpu: MemorySize = MemorySize(1.0, MemoryUnit.GB)
  override val maxMemoryPerCpu: MemorySize = MemorySize(8.0, MemoryUnit.GB)
  override val memoryFactor: MemorySize = MemorySize(256, MemoryUnit.MB)

  override def validateCpu(cpu: Refined[Int, Positive]): Int =
    // cpus must be divisible by 2 up to 32, and higher numbers must be divisible by 4
    cpu.value match {
      case cpu if cpu <= 32 => cpu + (cpu % 2)
      case cpu if cpu % 4 == 0 => cpu
      case cpu => cpu + (4 - (cpu % 4))
    }

  override def validateMemory(memory: MemorySize): MemorySize =
    memory.asMultipleOf(memoryFactor)
}

case object N2DCustomMachineType extends CustomMachineType {
  override val family: String = "n2d"
  override val vmTypePrefix: String = "n2d-"
  override val minMemoryPerCpu: MemorySize = MemorySize(0.5, MemoryUnit.GB)
  override val maxMemoryPerCpu: MemorySize = MemorySize(8.0, MemoryUnit.GB)
  override val memoryFactor: MemorySize = MemorySize(256, MemoryUnit.MB)

  override def validateCpu(cpu: Refined[Int, Positive]): Int = CustomMachineType.validateAmdCpu(cpu.value)

  override def validateMemory(memory: MemorySize): MemorySize =
    memory.asMultipleOf(memoryFactor)
}

/**
  * N4 machines only support Hyperdisk storage, and support at most 80 cpus and 640 GB of memory.
  */
case object N4CustomMachineType extends CustomMachineType {
  override val family: String = "n4"
  override val vmTypePrefix: String = "n4-"
  override val requiresHyperdisk: Boolean = true
  override val minMemoryPerCpu: MemorySize = MemorySize(2.0, MemoryUnit.GB)
  override val maxMemoryPerCpu: MemorySize = MemorySize(8.0, MemoryUnit.GB)
  override val memoryFactor: MemorySize = MemorySize(256, MemoryUnit.MB)
  override val maxCpu: Option[Int] = Option(80)
  // 80 cpus at 8 GB per cpu; extended memory is not used
  override val maxMemory: Option[MemorySize] = Option(MemorySize(640, MemoryUnit.GB))

  override def validateCpu(cpu: Refined[Int, Positive]): Int =
    // Any multiple of 2, at least 2. The maximum of 80 is enforced by `limitViolation`.
    2 max (cpu.value + (cpu.value % 2))

  override def validateMemory(memory: MemorySize): MemorySize =
    memory.asMultipleOf(memoryFactor)
}

/**
  * N4D machines only support Hyperdisk storage, and support at most 96 cpus and 768 GB of memory.
  */
case object N4DCustomMachineType extends CustomMachineType {
  override val family: String = "n4d"
  override val vmTypePrefix: String = "n4d-"
  override val requiresHyperdisk: Boolean = true
  override val minMemoryPerCpu: MemorySize = MemorySize(0.5, MemoryUnit.GB)
  override val maxMemoryPerCpu: MemorySize = MemorySize(8.0, MemoryUnit.GB)
  override val memoryFactor: MemorySize = MemorySize(256, MemoryUnit.MB)
  override val maxCpu: Option[Int] = Option(96)
  // 96 cpus at 8 GB per cpu; extended memory is not used
  override val maxMemory: Option[MemorySize] = Option(MemorySize(768, MemoryUnit.GB))

  // Requests above 96 cpus are rejected by `limitViolation` before reaching the shared helper's cap
  override def validateCpu(cpu: Refined[Int, Positive]): Int = CustomMachineType.validateAmdCpu(cpu.value)

  override def validateMemory(memory: MemorySize): MemorySize =
    memory.asMultipleOf(memoryFactor)
}

/**
  * E2 machines support at most 32 cpus and 128 GB of memory, and do not support local SSDs.
  */
case object E2CustomMachineType extends CustomMachineType {
  override val family: String = "e2"
  override val vmTypePrefix: String = "e2-"
  override val minMemoryPerCpu: MemorySize = MemorySize(0.5, MemoryUnit.GB)
  override val maxMemoryPerCpu: MemorySize = MemorySize(8.0, MemoryUnit.GB)
  override val memoryFactor: MemorySize = MemorySize(256, MemoryUnit.MB)

  override val maxCpu: Option[Int] = Option(32)
  override val maxMemory: Option[MemorySize] = Option(MemorySize(128, MemoryUnit.GB))
  override val supportsLocalSsd: Boolean = false

  override def validateCpu(cpu: Refined[Int, Positive]): Int =
    // Any multiple of 2, at least 2. The maximum of 32 is enforced by `limitViolation`.
    2 max (cpu.value + (cpu.value % 2))

  override def validateMemory(memory: MemorySize): MemorySize =
    memory.asMultipleOf(memoryFactor)
}
