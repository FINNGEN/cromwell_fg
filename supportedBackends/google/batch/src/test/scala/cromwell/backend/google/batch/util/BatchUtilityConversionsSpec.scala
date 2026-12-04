package cromwell.backend.google.batch.util

import common.assertion.CromwellTimeoutSpec
import cromwell.backend.google.batch.io.{BatchApiEmptyMountedDisk, DiskType, GcpBatchWorkingDisk}
import cromwell.backend.google.batch.models.{GcpBatchRuntimeAttributesSpecsMixin, MachineType, N4CustomMachineType}
import cromwell.core.path.DefaultPathBuilder
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BatchUtilityConversionsSpec
    extends AnyFlatSpec
    with CromwellTimeoutSpec
    with Matchers
    with GcpBatchRuntimeAttributesSpecsMixin {
  behavior of "BatchUtilityConversions"

  private val conversions = new BatchUtilityConversions {}

  private val disks = List(
    GcpBatchWorkingDisk(DiskType.SSD, 10),
    BatchApiEmptyMountedDisk(DiskType.HDD, 20, DefaultPathBuilder.get("/mnt/hdd")),
    BatchApiEmptyMountedDisk(DiskType.LOCAL, 375, DefaultPathBuilder.get("/mnt/local"))
  )

  it should "map disk types to Persistent Disk types by default" in {
    conversions.toDisks(disks).map(_.getNewDisk.getType) shouldBe List("pd-ssd", "pd-standard", "local-ssd")
  }

  it should "map SSD and HDD disk types to Hyperdisk Balanced for Hyperdisk-only machine families" in {
    conversions.toDisks(disks.take(2), hyperdiskOnly = true).map(_.getNewDisk.getType) shouldBe
      List("hyperdisk-balanced", "hyperdisk-balanced")
  }

  it should "round Hyperdisk Balanced disks up to the 4 GB minimum" in {
    val smallDisks = List(
      GcpBatchWorkingDisk(DiskType.SSD, 1),
      BatchApiEmptyMountedDisk(DiskType.HDD, 3, DefaultPathBuilder.get("/mnt/hdd")),
      BatchApiEmptyMountedDisk(DiskType.SSD, 4, DefaultPathBuilder.get("/mnt/ssd")),
      BatchApiEmptyMountedDisk(DiskType.HDD, 5, DefaultPathBuilder.get("/mnt/hdd2"))
    )
    conversions.toDisks(smallDisks, hyperdiskOnly = true).map(_.getNewDisk.getSizeGb) shouldBe List(4L, 4L, 4L, 5L)
    // Persistent Disks keep their requested size
    conversions.toDisks(smallDisks).map(_.getNewDisk.getSizeGb) shouldBe List(1L, 3L, 4L, 5L)
  }

  it should "round the boot disk of a Hyperdisk-only VM up to 4 GiB" in {
    // 4 GB converts to 3814 MiB, below the 4096 MiB minimum
    val small = expectedDefaults.copy(bootDiskSize = 4)
    conversions.convertGbToMib(small) shouldBe 3814L
    conversions.convertGbToMib(small.copy(machineFamily = Option(N4CustomMachineType))) shouldBe 4096L
    conversions.convertGbToMib(small.copy(machine = Option(MachineType("n4d-standard-4")))) shouldBe 4096L
    conversions.convertGbToMib(expectedDefaults.copy(machineFamily = Option(N4CustomMachineType))) shouldBe 28611L
  }

  it should "build a Hyperdisk Balanced boot disk without image or size" in {
    conversions.hyperdiskBootDisk.getType shouldBe "hyperdisk-balanced"
    conversions.hyperdiskBootDisk.getSizeGb shouldBe 0L
    conversions.hyperdiskBootDisk.getImage shouldBe ""
  }
}
