export const float64ToBytes = (value) => {
  const view = new DataView(new ArrayBuffer(8));
  view.setFloat64(0, value, false);
  return Array.from(new Uint8Array(view.buffer));
};

export const float64FromBytesImpl = (just) => (nothing) => (bytes) => {
  if (bytes.length !== 8) return nothing;
  const view = new DataView(new ArrayBuffer(8));
  bytes.forEach((byte, index) => view.setUint8(index, byte));
  return just(view.getFloat64(0, false));
};
