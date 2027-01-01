call welch_psd(x, FS, freq, pxx, nperseg=256_I4P, noverlap=128_I4P, window='hann')
call welch_psd(y, FS, freq, pyy, nperseg=256_I4P, noverlap=128_I4P, window='hann')
call coherence_1d(x, y, FS, freq, coh, phase=phase, nperseg=256_I4P, noverlap=128_I4P, window='hann')
