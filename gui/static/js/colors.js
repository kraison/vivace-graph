// A type's colour (GH #271): djb2 over the type's name, mod 360.
// Stable across sessions by construction (no randomness, no state).
// Hues moved once when type names went kebab on the wire (GH #277):
// the mapping is over whatever string the API sends, by design.

export function typeHue(type) {
  let h = 5381;
  for (let i = 0; i < type.length; i += 1) {
    h = ((h * 33) ^ type.charCodeAt(i)) >>> 0;
  }
  return h % 360;
}

export const nodeColor = (type) => `hsl(${typeHue(type)}, 55%, 50%)`;
export const edgeColor = (type) => `hsl(${typeHue(type)}, 45%, 55%)`;
