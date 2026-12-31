call pod_snapshots(snaps, pod, n_modes=12_I4P, subtract_mean=.true.)
call welch_psd(sig, FS, freq, psd, nperseg=256_I4P, noverlap=128_I4P, window='hann')
