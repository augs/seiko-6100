const tau = 2 * Math.PI;

// End-loaded cantilever: normalized deflection is u²(3-u)/2.
export function bladePoint(x, y, length, radians) {
  const u = Math.min(1, Math.max(0, x / length));
  const a = (radians * u * (3 - u)) / 2;
  return [x * Math.cos(a) - y * Math.sin(a), x * Math.sin(a) + y * Math.cos(a)];
}

export function keeperAt(gap) {
  const phase = (a, b) => {
    const u = Math.min(1, Math.max(0, (gap - a) / (b - a)));
    return u * u * (3 - 2 * u);
  };
  const feet = [0, 1, 2].map((i) => phase(i * 0.2 + 0.12, i * 0.2 + 0.2));
  return {
    rotation:
      (tau / 6) *
      (phase(0, 0.12) + 2 * phase(0.2, 0.32) + 2 * phase(0.4, 0.52)),
    lift(angle) {
      const t = ((((-angle * 3) / tau) % 3) + 3) % 3;
      const i = Math.floor(t);
      const u = Math.max(0, Math.min(1, (t - i - 0.23) / 0.54));
      return (
        0.15 * (feet[i] + (feet[(i + 1) % 3] - feet[i]) * u * u * (3 - 2 * u))
      );
    },
  };
}
