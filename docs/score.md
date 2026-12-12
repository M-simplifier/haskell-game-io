# Record a flight or play your own score

At 10 seconds the rider slips through the membrane in Tidal Glass. The
camera follows about 550 ms later. In *Soundings*, the creature's five
notes (D G B A G) return across the glass with every interval inverted
(G♯ D♯ B C♯ D♯). To hear just that crossing, render a two-second cut.

```powershell
cabal run gameio -- sound --at 9 --fps 60 --frames 120 --out crossing
```

Use a new output directory. `crossing/scene.wav` contains 96,000 stereo
audio frames at 48 kHz. Here `--frames` counts **video** frames. For the
full 20 seconds use `sound --out full`. Pass the same `--input scene.take`
to `sound` and `capture` to score a recorded flight. Camera edits leave the
sound unchanged. Steering changes the wind, wing strokes and spray.

[The flight mixer](../examples/tidal/Tidal/Sound.hs) interpolates controls
between 120 Hz simulation ticks. A cut starts at `round(start * 48000)`
and stops before `round(end * 48000)`. Keeping the original frame numbers
preserves the noise, the envelopes and the tails of notes already sounding.
The command never opens an audio device.

## Use the stereo API in a game

[GameIO.Audio.Score](../src/native/GameIO/Audio/Score.hs), exposed by
`haskell-game-io:audio`, takes a function from a zero-based audio frame to
two Float samples. This one-second tone can go straight to a file or to
an open [audio session](audio-validation.md).

```haskell
import GameIO.Audio qualified as Audio
import GameIO.Audio.Score

tone :: Int -> StereoSample
tone i = StereoSample x x
  where
    t = fromIntegral i / 48000
    x = 0.2 * sin (pi*t) * sin (2*pi*440*t)

save :: IO ()
save = writeWave "tone.wav" 48000 48000 tone

play :: Audio.Audio -> IO Audio.Voice
play device = do
  pcm <- renderStereo 48000 48000 tone
  Audio.playSound device pcm Audio.defaultVoiceOptions
```

For a stream, render a block starting at frame `k` with
`renderStereo rate count (\i -> score (k+i))` and submit it with
`Audio.writeStream`. Both destinations clip finite samples to [−1, 1]
and reject nonfinite ones with the interleaved sample index. `writeWave`
writes [RIFF](https://learn.microsoft.com/en-us/windows/win32/xaudio2/resource-interchange-file-format--riff-)
PCM16 in bounded blocks, rounding to nearest with ties to even.

Tidal Glass prepares the [music](../examples/tidal/Tidal/Sound/Music.hs)
and [reverberation](../examples/tidal/Tidal/Sound/Synthesis.hs) once.
Four delays feed one another through an orthogonal matrix, a
[feedback delay network](https://ccrma.stanford.edu/~jos/pasp/Feedback_Delay_Networks_FDN.html).
During play a producer follows timestamped shots, queues up to 40 ms of
stereo sound and crossfades for 5 ms on seeks and rate changes. Device
buffering and display latency affect when the result reaches the player.

## Checks on Windows x64

`cabal test audio-mixer tidal-sound` checks sample conversion, continuity,
camera and steering edits, and exact cuts including the last audio frame.
Neither suite needs speakers.

With GHC 9.14.1 and `-O2`, one fresh process took 2.97 seconds to synthesize
and write the default flight using `writeSound`. The 960,000 stereo frames
peaked at 0.666 of full scale with RMS 0.147 across both channels. A separate
in-memory run of the live producer and mixer covered pause, seek and
quarter speed. It mixed 528 ten-millisecond blocks with zero starved frames.
That run used a simulated endpoint. It did not measure WASAPI deadlines
or acoustic output.
