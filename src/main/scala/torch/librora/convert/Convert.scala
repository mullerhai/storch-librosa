package torch.librora.convert

object Convert {
  /**
   * Convert frame indices to audio sample indices.
   *
   * @param frames    Array of frame indices.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Array of sample indices corresponding to each frame.
   */
  def framesToSamples(frames: Array[Int], hopLength: Int, offset: Int): Array[Int] = {
    val samples = new Array[Int](frames.length)
    for (i <- 0 until frames.length) {
      samples(i) = framesToSamples(frames(i), hopLength, offset)
    }
    samples
  }

  /**
   * Convert frame indices to audio sample indices.
   *
   * @param frame     Frame index.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Number of sample index corresponding to frame.
   */
  def framesToSamples(frame: Int, hopLength: Int, offset: Int): Int = frame * hopLength + offset

  /**
   * Convert sample indices into STFT frames.
   *
   * @param samples   Array of sample indices.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Array of frame indices corresponding to each sample.
   */
  def samplesToFrames(samples: Array[Int], hopLength: Int, offset: Int): Array[Int] = {
    val frames = new Array[Int](samples.length)
    for (i <- 0 until samples.length) {
      frames(i) = samplesToFrames(samples(i), hopLength, offset)
    }
    frames
  }

  /**
   * Convert sample indices into STFT frames.
   *
   * @param sample    Sample index.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Number of frame index corresponding to sample.
   */
  def samplesToFrames(sample: Int, hopLength: Int, offset: Int): Int = Math.floor((sample - offset) / hopLength.toDouble).toInt

  /**
   * Convert frame counts to time (seconds).
   *
   * @param frames    Array of frame indices.
   * @param sr        Audio sampling rate.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Array of time values corresponding to each frame.
   */
  def framesToTime(frames: Array[Int], sr: Double, hopLength: Int, offset: Int): Array[Double] = {
    val samples = framesToSamples(frames, hopLength, offset)
    samplesToTime(samples, sr)
  }

  /**
   * Convert frame counts to time (seconds).
   *
   * @param frame     Frame index.
   * @param sr        Audio sampling rate.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Number of time value corresponding to frame.
   */
  def framesToTime(frame: Int, sr: Double, hopLength: Int, offset: Int): Double = {
    val sample = framesToSamples(frame, hopLength, offset)
    samplesToTime(sample, sr)
  }

  /**
   * Convert time stamps into STFT frames.
   *
   * @param times     Array of time values.
   * @param sr        Audio sampling rate.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Array of frame indices corresponding to each time value.
   */
  def timeToFrames(times: Array[Double], sr: Double, hopLength: Int, offset: Int): Array[Int] = {
    val samples = timeToSamples(times, sr)
    samplesToFrames(samples, hopLength, offset)
  }

  /**
   * Convert time stamps into STFT frames.
   *
   * @param time      Time (in seconds).
   * @param sr        Audio sampling rate.
   * @param hopLength Number of samples between successive frames.
   * @param offset    Offset to counteract windowing effects when using a non-centered STFT [nFft // 2].
   * @return Number of frame index corresponding to time value.
   */
  def timeToFrames(time: Double, sr: Double, hopLength: Int, offset: Int): Int = {
    val sample = timeToSamples(time, sr)
    samplesToFrames(sample, hopLength, offset)
  }

  /**
   * Convert timestamps (in seconds) to sample indices.
   *
   * @param times Array of time values (in seconds).
   * @param sr    Sampling rate.
   * @return Array of sample indices corresponding to each time value.
   */
  def timeToSamples(times: Array[Double], sr: Double): Array[Int] = {
    val samples = new Array[Int](times.length)
    for (i <- 0 until times.length) {
      samples(i) = timeToSamples(times(i), sr)
    }
    samples
  }

  /**
   * Convert timestamps (in seconds) to sample indices.
   *
   * @param time Time value or array of time values (in seconds).
   * @param sr   Sampling rate.
   * @return Number of sample index corresponding to time value.
   */
  def timeToSamples(time: Double, sr: Double): Int = (time * sr).toInt

  /**
   * Convert sample indices to time (in seconds).
   *
   * @param samples Array of sample indices.
   * @param sr      Sampling rate.
   * @return Array of time values corresponding to each sample.
   */
  def samplesToTime(samples: Array[Int], sr: Double): Array[Double] = {
    val times = new Array[Double](samples.length)
    for (i <- 0 until samples.length) {
      times(i) = samplesToTime(samples(i), sr)
    }
    times
  }

  /**
   * Convert sample indices to time (in seconds).
   *
   * @param sample Sample index.
   * @param sr     Sampling rate.
   * @return Number of time value corresponding to sample.
   */
  def samplesToTime(sample: Int, sr: Double): Double = sample / sr

  /**
   * Convert block indices to frame indices.
   *
   * @param blocks      Array of block indices.
   * @param blockLength The number of frames per block.
   * @return Array of frame indices corresponding to each block.
   */
  def blocksToFrames(blocks: Array[Int], blockLength: Int): Array[Int] = {
    val frames = new Array[Int](blocks.length)
    for (i <- 0 until blocks.length) {
      frames(i) = blocksToFrames(blocks(i), blockLength)
    }
    frames
  }

  /**
   * Convert block indices to frame indices.
   *
   * @param block       Block index.
   * @param blockLength The number of frames per block.
   * @return Number of frame index corresponding to block.
   */
  def blocksToFrames(block: Int, blockLength: Int): Int = block * blockLength

  /**
   * Convert block indices to sample indices.
   *
   * @param blocks      Array of block indices.
   * @param blockLength The number of frames per block.
   * @param hopLength   The number of samples to advance between frames.
   * @return Array of sample indices corresponding to each block.
   */
  def blocksToSamples(blocks: Array[Int], blockLength: Int, hopLength: Int): Array[Int] = {
    val frames = blocksToFrames(blocks, blockLength)
    framesToSamples(frames, hopLength, 0)
  }

  /**
   * Convert block indices to sample indices.
   *
   * @param block       Block index.
   * @param blockLength The number of frames per block.
   * @param hopLength   The number of samples to advance between frames.
   * @return Number of sample index corresponding to block.
   */
  def blocksToSamples(block: Int, blockLength: Int, hopLength: Int): Int = {
    val frame = blocksToFrames(block, blockLength)
    framesToSamples(frame, hopLength, 0)
  }

  /**
   * Convert block indices to time (in seconds).
   *
   * @param blocks      Array of block indices.
   * @param blockLength The number of frames per block.
   * @param hopLength   The number of samples to advance between frames.
   * @param sr          The sampling rate (samples per second).
   * @return Array of time values corresponding to each block.
   */
  def blocksToTime(blocks: Array[Int], blockLength: Int, hopLength: Int, sr: Double): Array[Double] = {
    val samples = blocksToSamples(blocks, blockLength, hopLength)
    samplesToTime(samples, sr)
  }

  /**
   * Convert block indices to time (in seconds).
   *
   * @param block       Block index.
   * @param blockLength The number of frames per block.
   * @param hopLength   The number of samples to advance between frames.
   * @param sr          The sampling rate (samples per second).
   * @return Number of time value corresponding to block.
   */
  def blocksToTime(block: Int, blockLength: Int, hopLength: Int, sr: Double): Double = {
    val sample = blocksToSamples(block, blockLength, hopLength)
    samplesToTime(sample, sr)
  }

  /**
   * Convert frequency (Hz) to mel scale.
   *
   * @param frequencies Array of frequencies (in Hz).
   * @param htk         If true, use HTK formula instead of Slaney.
   * @return Array of mel values corresponding to each frequency.
   */
  def hzToMel(frequencies: Array[Double], htk: Boolean): Array[Double] = {
    val mels = new Array[Double](frequencies.length)
    for (i <- 0 until frequencies.length) {
      mels(i) = hzToMel(frequencies(i), htk)
    }
    mels
  }

  /**
   * Convert frequency (Hz) to mel scale.
   *
   * @param frequency Frequency (in Hz).
   * @param htk       If true, use HTK formula instead of Slaney.
   * @return Number of mel value corresponding to frequency.
   */
  def hzToMel(frequency: Double, htk: Boolean): Double = {
    var mel = .0
    if (htk) mel = 2595.0 * Math.log10(1.0 + frequency / 700.0)
    else {
      val f_min = 0.0
      val f_sp = 200.0 / 3
      val min_log_hz = 1000.0
      val min_log_mel = (min_log_hz - f_min) / f_sp
      val logstep = Math.log(6.4) / 27.0
      if (frequency >= min_log_hz) mel = min_log_mel + Math.log(frequency / min_log_hz) / logstep
      else mel = (frequency - f_min) / f_sp
    }
    mel
  }

  /**
   * Convert mel scale to frequency (Hz).
   *
   * @param mels Array of mel values.
   * @param htk  If true, use HTK formula instead of Slaney.
   * @return Array of frequencies corresponding to each mel value.
   */
  def melToHz(mels: Array[Double], htk: Boolean): Array[Double] = {
    val frequencies = new Array[Double](mels.length)
    for (i <- 0 until mels.length) {
      frequencies(i) = melToHz(mels(i), htk)
    }
    frequencies
  }

  /**
   * Convert mel scale to frequency (Hz).
   *
   * @param mel Mel value.
   * @param htk If true, use HTK formula instead of Slaney.
   * @return Number of frequency corresponding to mel value.
   */
  def melToHz(mel: Double, htk: Boolean): Double = {
    var frequency = .0
    if (htk) frequency = 700.0 * (Math.pow(10.0, mel / 2595.0) - 1.0)
    else {
      val f_min = 0.0
      val f_sp = 200.0 / 3
      val min_log_hz = 1000.0
      val min_log_mel = (min_log_hz - f_min) / f_sp
      val logstep = Math.log(6.4) / 27.0
      if (mel >= min_log_mel) frequency = min_log_hz * Math.exp(logstep * (mel - min_log_mel))
      else frequency = f_min + f_sp * mel
    }
    frequency
  }

  /**
   * Convert a power spectrogram to decibel (dB) units.
   *
   * @param S     The power spectrogram.
   * @param ref   The reference value for dB scaling.
   * @param amin  The minimum threshold for numerical stability.
   * @param topDB The threshold for clipping the output.
   * @return The dB-scaled spectrogram.
   */
  def powerToDB(S: Array[Array[Double]], ref: Double, amin: Double, topDB: java.lang.Double): Array[Array[Double]] = {
    val nFreq = S.length
    val nTime = S(0).length
    val SDB =  Array.ofDim[Double](nFreq, nTime) // new Array[Array[Double]](nFreq, nTime)
    for (f <- 0 until nFreq) {
      for (t <- 0 until nTime) {
        SDB(f)(t) = 10 * Math.log10(Math.max(amin, S(f)(t)) / ref)
      }
    }
    if (topDB != null) {
      var maxDB = Double.NegativeInfinity
      for (f <- 0 until nFreq) {
        for (t <- 0 until nTime) {
          if (SDB(f)(t) > maxDB) maxDB = SDB(f)(t)
        }
      }
      val threshold = maxDB - topDB
      for (f <- 0 until nFreq) {
        for (t <- 0 until nTime) {
          SDB(f)(t) = Math.max(SDB(f)(t), threshold)
        }
      }
    }
    SDB
  }

  /**
   * Convert a dB-scaled spectrogram back to power units.
   *
   * @param SDB The dB-scaled spectrogram.
   * @param ref The reference value used for dB scaling.
   * @return The power spectrogram.
   */
  def dbToPower(SDB: Array[Array[Double]], ref: Double): Array[Array[Double]] = {
    val nFreq = SDB.length
    val nTime = SDB(0).length
    val S =  Array.ofDim[Double](nFreq, nTime) //new Array[Array[Double]](nFreq, nTime)
    for (f <- 0 until nFreq) {
      for (t <- 0 until nTime) {
        S(f)(t) = ref * Math.pow(10, SDB(f)(t) / 10)
      }
    }
    S
  }

  /**
   * Convert an amplitude spectrogram to decibel (dB) units.
   *
   * @param S     The amplitude spectrogram.
   * @param ref   The reference value for dB scaling.
   * @param amin  The minimum threshold for numerical stability.
   * @param topDB The threshold for clipping the output.
   * @return The dB-scaled spectrogram.
   */
  def amplitudeToDB(S: Array[Array[Double]], ref: Double, amin: Double, topDB:java.lang.Double): Array[Array[Double]] = {
    val nFreq = S.length
    val nTime = S(0).length
    val SDB =  Array.ofDim[Double](nFreq, nTime) // new Array[Array[Double]](nFreq, nTime)
    for (f <- 0 until nFreq) {
      for (t <- 0 until nTime) {
        SDB(f)(t) = 20 * Math.log10(Math.max(amin, S(f)(t)) / ref)
      }
    }
    if (topDB != null) {
      var maxDB = Double.NegativeInfinity //NEGATIVE_INFINITY
      for (f <- 0 until nFreq) {
        for (t <- 0 until nTime) {
          if (SDB(f)(t) > maxDB) maxDB = SDB(f)(t)
        }
      }
      val threshold = maxDB - topDB
      for (f <- 0 until nFreq) {
        for (t <- 0 until nTime) {
          SDB(f)(t) = Math.max(SDB(f)(t), threshold)
        }
      }
    }
    SDB
  }

  /**
   * Convert a dB-scaled spectrogram back to amplitude units.
   *
   * @param SDB The dB-scaled spectrogram.
   * @param ref The reference value used for dB scaling.
   * @return The amplitude spectrogram.
   */
  def dbToAmplitude(SDB: Array[Array[Double]], ref: Double): Array[Array[Double]] = {
    val nFreq = SDB.length
    val nTime = SDB(0).length
    val S =  Array.ofDim[Double](nFreq, nTime) // new Array[Array[Double]](nFreq, nTime)
    for (f <- 0 until nFreq) {
      for (t <- 0 until nTime) {
        S(f)(t) = ref * Math.pow(10, SDB(f)(t) / 20)
      }
    }
    S
  }
}