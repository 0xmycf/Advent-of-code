export function panic(message) {
  console.log("Panic: " + message);
  process.exit(1);
}

export function any_with(needle, haystack, f) {
  for (var elem of haystack) {
    if (f(needle, elem)) {
      return true;
    }
  }
  return false;
}
