package torch.librora.filter

import torch.librora.convert.Convert.{hzToMel, melToHz}

import java.lang.Math.pow

object Filter {
  /**
   * Create a Mel filter-bank
   *
   * @param sr    Sampling rate of the incoming signal (must be greater than 0).
   * @param nFft  Number of FFT components (must be greater than 0).
   * @param nMels Number of Mel bands to generate (default is 128).
   * @param fmin  Lowest frequency (in Hz, must be greater than or equal to 0).
   * @param fmax  Highest frequency (in Hz, must be greater than 0).
   * @param htk   If `true`, use the HTK formula for Mel scale conversion.
   *              Otherwise, use the Slaney formula.
   * @return A Mel transform matrix of shape (nMels, 1 + nFft / 2).
   */
  def mel(sr: Double, nFft: Int, nMels: Int, fmin: Double, fmax: Double, htk: Boolean): Array[Array[Double]] = {
    val fftFrequencies = fftFrequenciesFunc(sr, nFft)
    val melFrequencies = melFrequenciesFunc(nMels + 2, fmin, fmax, htk)
    val fdiff = new Array[Double](melFrequencies.length - 1)
    for (i <- 0 until melFrequencies.length - 1) {
      fdiff(i) = melFrequencies(i + 1) - melFrequencies(i)
    }
    val weights =  Array.ofDim[Double](nMels, 1 + nFft / 2) //new Array[Array[Double]](nMels, 1 + nFft / 2)
    for (i <- 0 until nMels) {
      for (j <- 0 until fftFrequencies.length) {
        val lower = -(melFrequencies(i) - fftFrequencies(j)) / fdiff(i)
        val upper = (melFrequencies(i + 2) - fftFrequencies(j)) / fdiff(i + 1)
        weights(i)(j) = Math.max(0, Math.min(lower, upper))
      }
    }
    if (htk) for (i <- 0 until nMels) {
      for (j <- 0 until fftFrequencies.length) {
        weights(i)(j) = 700.0 * (pow(10.0, weights(i)(j) / 2595.0) - 1.0)
      }
    }
    else {
      val enorm = new Array[Double](nMels)
      for (i <- 0 until nMels) {
        enorm(i) = 2.0 / (melFrequencies(i + 2) - melFrequencies(i))
        for (j <- 0 until fftFrequencies.length) {
          weights(i)(j) *= enorm(i)
        }
      }
    }
    weights
  }

  /**
   * Apply mel-filters to spectrogram.
   *
   * @param spectrogram Spectrogram.
   * @param melFilters  Mel-filters.
   * @return MelSpectrogram.
   */
  def applyMelFilters(spectrogram: Array[Array[Double]], melFilters: Array[Array[Double]], nMels: Int, nFft: Int): Array[Array[Double]] = {
    val nFrames = spectrogram(0).length
    val melSpectrogram = Array.ofDim[Double](nMels, nFrames) // new Array[Array[Double]](nMels, nFrames)
    for (i <- 0 until nMels) {
      for (j <- 0 until nFrames) {
        var sum = 0d
        for (k <- 0 until 1 + nFft / 2) {
          sum = sum + melFilters(i)(k) * spectrogram(k)(j)
        }
        melSpectrogram(i)(j) = sum
      }
    }
    melSpectrogram
  }

  /**
   * Compute the center frequencies of FFT bins.
   *
   * @param sr   Audio sampling rate.
   * @param nFft FFT window size.
   * @return Array of FFT bin frequencies.
   */
  def fftFrequenciesFunc(sr: Double, nFft: Int): Array[Double] = {
    val freqs = new Array[Double](nFft / 2 + 1)
    for (i <- 0 until freqs.length) {
      freqs(i) = i * sr / nFft
    }
    freqs
  }

  /**
   * Compute the center frequencies of mel bins.
   *
   * @param nMel Number of mel bins.
   * @param fMin Minimum frequency (Hz).
   * @param fMax Maximum frequency (Hz).
   * @param htk  If true, use HTK formula instead of Slaney.
   * @return Array of mel bin frequencies.
   */
  def melFrequenciesFunc(nMel: Int, fMin: Double, fMax: Double, htk: Boolean): Array[Double] = {
    val mels = new Array[Double](nMel)
    val minMel = hzToMel(Array[Double](fMin), htk)(0)
    val maxMel = hzToMel(Array[Double](fMax), htk)(0)
    val deltaMel = (maxMel - minMel) / (nMel - 1)
    for (i <- 0 until nMel) {
      mels(i) = minMel + i * deltaMel
    }
    melToHz(mels, htk)
  }
}