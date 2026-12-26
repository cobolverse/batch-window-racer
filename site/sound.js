// Every sound is made here as it plays: an engine with gears, wind, the rumble strip, and the
// one-shots RACE asks for in SOUNDS. There are no audio files.

export function createSound() {
  let ac = null, out, engine, wind, rumble, whine, muted = false, gearWas = 0;
  const noise = (seconds) => {
    const b = ac.createBuffer(1, ac.sampleRate * seconds, ac.sampleRate), d = b.getChannelData(0);
    for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1;
    return b;
  };
  function loop(buffer, type, freq, q) {
    const src = ac.createBufferSource(); src.buffer = buffer; src.loop = true;
    const f = ac.createBiquadFilter(); f.type = type; f.frequency.value = freq; f.Q.value = q;
    const g = ac.createGain(); g.gain.value = 0;
    src.connect(f).connect(g).connect(out); src.start();
    return { f, g };
  }
  function start() {
    if (ac) { ac.resume(); return; }
    ac = new AudioContext();
    const comp = ac.createDynamicsCompressor(); comp.threshold.value = -14; comp.ratio.value = 4;
    out = ac.createGain(); out.gain.value = muted ? 0 : 0.7;
    out.connect(comp).connect(ac.destination);
    // The engine: two saws a fifth apart through a filter that opens with the throttle.
    const g = ac.createGain(); g.gain.value = 0;
    const f = ac.createBiquadFilter(); f.type = "lowpass"; f.Q.value = 6;
    const shaper = ac.createWaveShaper();
    const curve = new Float32Array(256); for (let i = 0; i < 256; i++) { const x = i / 128 - 1; curve[i] = Math.tanh(x * 2.5); }
    shaper.curve = curve;
    const oscs = [["sawtooth", 1, 0.5], ["square", 0.5, 0.35], ["sawtooth", 1.5, 0.25]].map(([type, ratio, level]) => {
      const o = ac.createOscillator(), l = ac.createGain(); o.type = type; l.gain.value = level;
      o.connect(l).connect(shaper); o.start(); return { o, ratio };
    });
    shaper.connect(f).connect(g).connect(out);
    engine = { g, f, oscs };
    const hiss = noise(2);
    wind = loop(hiss, "bandpass", 900, 0.6);
    rumble = loop(hiss, "lowpass", 140, 2);
    const w = ac.createOscillator(), wg = ac.createGain(); w.type = "triangle"; wg.gain.value = 0; w.connect(wg).connect(out); w.start();
    whine = { o: w, g: wg };
  }
  const now = () => ac.currentTime;
  function blip(freq, to, seconds, type = "square", level = 0.25, delay = 0) {
    const o = ac.createOscillator(), g = ac.createGain(), t = now() + delay;
    o.type = type; o.frequency.setValueAtTime(freq, t); o.frequency.exponentialRampToValueAtTime(Math.max(20, to), t + seconds);
    g.gain.setValueAtTime(level, t); g.gain.exponentialRampToValueAtTime(0.001, t + seconds);
    o.connect(g).connect(out); o.start(t); o.stop(t + seconds + 0.05);
  }
  function burst(seconds, freq, level, type = "lowpass", to = freq) {
    const src = ac.createBufferSource(); src.buffer = noise(seconds);
    const f = ac.createBiquadFilter(); f.type = type; f.frequency.setValueAtTime(freq, now()); f.frequency.exponentialRampToValueAtTime(to, now() + seconds);
    const g = ac.createGain(); g.gain.setValueAtTime(level, now()); g.gain.exponentialRampToValueAtTime(0.001, now() + seconds);
    src.connect(f).connect(g).connect(out); src.start();
  }
  /** Follow RACE: L is its LINKAGE, after RUN. */
  function update(L, playing) {
    if (!ac) return;
    const t = now(), pct = Math.max(0, L.KMH_NOW / 300);
    const gear = Math.min(5, Math.floor(pct * 5.2)), rpm = Math.min(1.15, pct * 5.2 - gear);
    const base = 46 + rpm * 120 + gear * 9 + L.BOOSTING * 25, open = playing ? 1 : 0.35;
    for (const { o, ratio } of engine.oscs) o.frequency.setTargetAtTime(base * ratio, t, 0.03);
    engine.f.frequency.setTargetAtTime(300 + 2600 * (L.THROTTLE * 0.7 + 0.3) * (0.4 + pct) + L.BOOSTING * 1500, t, 0.05);
    engine.g.gain.setTargetAtTime((0.10 + 0.12 * L.THROTTLE) * open * (L.ENGINE_DEAD ? 0.15 : 1), t, 0.05);
    if (gear !== gearWas && playing) { if (gear > gearWas) burst(0.08, 2000, 0.12, "bandpass"); gearWas = gear; }
    wind.g.gain.setTargetAtTime(0.25 * pct * pct + 0.15 * L.BOOSTING, t, 0.1);
    wind.f.frequency.setTargetAtTime(500 + 2200 * pct, t, 0.1);
    rumble.g.gain.setTargetAtTime(L.SFX_RUMBLE ? 0.5 * Math.min(1, pct * 3) : 0, t, 0.03);
    whine.o.frequency.setTargetAtTime(900 + 900 * pct, t, 0.05);
    whine.g.gain.setTargetAtTime(L.BOOSTING * 0.05, t, 0.08);
    if (L.SFX_HIT) { burst(0.18, 900, 0.6); blip(160, 60, 0.15, "square", 0.3); }
    if (L.SFX_CRASH) { burst(0.5, 1800, 0.9, "lowpass", 120); blip(110, 30, 0.4, "sawtooth", 0.5); }
    if (L.SFX_PASS) burst(0.35, 400, 0.35, "bandpass", 3000);
    if (L.SFX_NEAR) { blip(880, 1760, 0.12, "triangle", 0.18); blip(1320, 2640, 0.12, "triangle", 0.12, 0.07); }
    if (L.SFX_PIT) blip(1200, 1250, 0.07, "sine", 0.18);
    if (L.SFX_BEEP) blip(440, 440, 0.25, "square", 0.25);
    if (L.SFX_GO) blip(880, 880, 0.6, "square", 0.3);
    if (L.SFX_ABEND) { blip(600, 90, 0.7, "sawtooth", 0.35); blip(300, 45, 0.7, "square", 0.2); }
    if (L.SFX_END) [523, 659, 784, 1047].forEach((f, i) => blip(f, f, 0.35, "triangle", 0.25, i * 0.12));
  }
  return {
    start, update,
    get muted() { return muted; },
    set muted(m) { muted = m; if (out) out.gain.setTargetAtTime(m ? 0 : 0.7, now(), 0.02); },
  };
}
