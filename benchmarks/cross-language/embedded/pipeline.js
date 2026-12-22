const input = Array.from({ length: 64 }, (_, i) => i);

function pipeline() {
  const mapped = input.map(x => x + 1);
  const mirrored = mapped.concat(mapped.slice().reverse());
  return mirrored.filter(x => x >= 32).length;
}
