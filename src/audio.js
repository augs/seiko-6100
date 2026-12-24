export class AudioPad extends HTMLElement {
  connectedCallback() {
    this.addEventListener("click", this.unlock);
    window.addEventListener("pointerdown", this.resume, { passive: true });
  }
  disconnectedCallback() {
    this.removeEventListener("click", this.unlock);
    window.removeEventListener("pointerdown", this.resume);
    this.context?.close();
    this.context = null;
  }
  // Browsers only start audio inside a gesture. Only the speaker button may
  // create the context; later gestures just wake it while sound is on.
  unlock = () => {
    if (!this.context) {
      const ctx = (this.context = new AudioContext({
        latencyHint: "interactive",
      }));
      this.samples = this.bank.samples.map((pcm) => {
        const buffer = ctx.createBuffer(1, pcm.length, this.bank.rate);
        buffer.copyToChannel(Float32Array.from(pcm), 0);
        return buffer;
      });
    }
    if (this.context.state !== "running") this.context.resume();
  };
  resume = () => {
    if (this.context && this.classList.contains("audible")) this.unlock();
  };
  set queue({ seq, events }) {
    if (seq === this.lastSeq) return;
    this.lastSeq = seq;
    if (!events.length) return;
    this.unlock();
    const ctx = this.context;
    if (document.hidden) return;
    const play = () => {
      const now = ctx.currentTime;
      for (const event of events) {
        const voice = ctx.createBufferSource(),
          level = ctx.createGain();
        voice.buffer = this.samples[event.clip];
        level.gain.value = event.gain;
        voice.connect(level).connect(ctx.destination);
        voice.start(now + event.delay);
      }
    };
    if (ctx.state === "running") play();
    else
      ctx
        .resume()
        .then(play)
        .catch(() => {});
  }
}
