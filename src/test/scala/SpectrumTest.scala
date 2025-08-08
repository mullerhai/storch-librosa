import org.apache.commons.math3.complex.Complex
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Test
import torch.librora.spectrum.Spectrum.{istft, stft}

object SpectrumTest {
  private val EPS = 1e-6

  def generateSineWave(frequency: Double, samplingRate: Int, duration: Double): Array[Double] = {
    val numSamples = (samplingRate * duration).toInt
    val sineWave = new Array[Double](numSamples)
    val time = new Array[Double](numSamples)
    for (i <- 0 until numSamples) {
      time(i) = i / samplingRate.toDouble
      sineWave(i) = Math.sin(2 * Math.PI * frequency * time(i))
    }
    sineWave
  }
}

class SpectrumTest {
  @Test def testStftWCenter(): Unit = {
    val originalSignal = SpectrumTest.generateSineWave(440, 16000, 1.0)
    val nFft = 1024
    val hopLength = 256
    val winLength = 512
    val center = true
    val windowName = "hann"
    val stftMatrix = stft(originalSignal, nFft, hopLength, windowName, winLength, center)
    val reconstructedSignal = istft(stftMatrix, nFft, hopLength, windowName, winLength, center)
    for (i <- 1 until reconstructedSignal.length) {
      assertEquals(originalSignal(i), reconstructedSignal(i), SpectrumTest.EPS, "Value " + i + " does not match")
    }
  }

  @Test def testStftWOCenter(): Unit = {
    val originalSignal = SpectrumTest.generateSineWave(440, 16000, 1.0)
    val nFft = 1024
    val hopLength = 256
    val winLength = 512
    val center = false
    val windowName = "hann"
    val stftMatrix = stft(originalSignal, nFft, hopLength, windowName, winLength, center)
    val reconstructedSignal = istft(stftMatrix, nFft, hopLength, windowName, winLength, center)
    for (i <- winLength / 2 + 1 until reconstructedSignal.length - winLength / 2) {
      println(s"originalSignal(i) ${originalSignal(i)}, reconstructedSignal(i) ${reconstructedSignal(i)} ")
      assertEquals(originalSignal(i), reconstructedSignal(i), SpectrumTest.EPS, "Value " + i + " does not match")
    }
  }
}