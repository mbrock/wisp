const input = Array.from({ length: 128 }, (_, i) => i < 63 ? "a" : "bc");

function fields() {
  return input.join("/").split("/");
}
