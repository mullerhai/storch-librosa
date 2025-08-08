package torch.librora.feature

import org.apache.commons.math3.complex.Complex
import torch.librora.convert.Convert.powerToDB
import torch.librora.filter.Filter.{applyMelFilters, mel}
import torch.librora.spectrum.Spectrum.{dct, stft}

import java.util

class MfccFeature extends AudioFeatureConfiguration {
  /**
   * Compute mel-frequency cepstral coefficients
   *
   * @param y Input signal.
   * @return Array of mel-frequency cepstral coefficients
   */
  def extract(y: Array[Double]): Array[Array[Double]] = {
    val spectrogram = stft(y, nFft, hopLength, "hann", nFft, true)
    val winSize = nFft / 2 + 1
    val nFrames = y.length / winSize + 1
    val powerSpectrogram = Array.ofDim[Double](winSize, nFrames) // new Array[Array[Double]](winSize, nFrames)
    for (i <- 0 until winSize) {
      for (j <- 0 until nFrames) {
        val real = spectrogram(i)(j).getReal
        val imag = spectrogram(i)(j).getImaginary
        powerSpectrogram(i)(j) = real * real + imag * imag
      }
    }
    val melFilters = mel(sampleRate, nFft, 128, fMin, fMax, false)
    var melSpectrogram = applyMelFilters(powerSpectrogram, melFilters, 128, nFft)
    melSpectrogram = powerToDB(melSpectrogram, 1.0, 1e-10, 80.0)
    val mfcc = dct(melSpectrogram)
    util.Arrays.copyOf(mfcc, featureSize)
  }
}