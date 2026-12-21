function summarize(rows) {
  let added = 0, deleted = 0, large = 0, biggest = 0;
  for (let i = 0; i < rows.length; i++) {
    const row = rows[i];
    const a = row[0], d = row[1], size = a + d;
    added += a;
    deleted += d;
    if (size >= 100) large++;
    if (size > biggest) biggest = size;
  }
  return [added, deleted, large, biggest];
}
