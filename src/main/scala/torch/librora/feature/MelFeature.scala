package torch.librora.feature

import org.apache.commons.math3.complex.Complex
import torch.librora.filter.Filter.{applyMelFilters, mel}
import torch.librora.spectrum.Spectrum.stft

class MelFeature extends AudioFeatureConfiguration {
  /**
   * Compute a mel spectrogram.
   *
   * @param y Input signal.
   * @return Array of mel spectrogram.
   */
  def extract(y: Array[Double]): Array[Array[Double]] = {
    val spectrogram = stft(y, nFft, hopLength, "hann", nFft, true)
    val winSize = nFft / 2 + 1
    val nFrames = y.length / winSize + 1
    val powerSpectrogram =  Array.ofDim[Double](winSize, nFrames) // new Array[Array[Double]](winSize, nFrames)
    for (i <- 0 until winSize) {
      for (j <- 0 until nFrames) {
        val real = spectrogram(i)(j).getReal
        val imag = spectrogram(i)(j).getImaginary
        powerSpectrogram(i)(j) = real * real + imag * imag
      }
    }
    val melFilters = mel(sampleRate, nFft, featureSize, fMin, fMax, false)
    applyMelFilters(powerSpectrogram, melFilters, featureSize, nFft)
  }
}