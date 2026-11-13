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

export const float32ToBytes = (value) => {
  const view = new DataView(new ArrayBuffer(4));
  view.setFloat32(0, value, false);
  return Array.from(new Uint8Array(view.buffer));
};

export const float32FromBytesImpl = (just) => (nothing) => (bytes) => {
  if (bytes.length !== 4) return nothing;
  const view = new DataView(new ArrayBuffer(4));
  bytes.forEach((byte, index) => view.setUint8(index, byte));
  return just(view.getFloat32(0, false));
};

export const int64ToBytes = (value) => {
  const view = new DataView(new ArrayBuffer(8));
  view.setBigInt64(0, BigInt(Math.trunc(value)), false);
  return Array.from(new Uint8Array(view.buffer));
};

const LIMIT = 9007199254740992n; // 2^53

export const int64FromBytesImpl = (just) => (nothing) => (bytes) => {
  if (bytes.length !== 8) return nothing;
  const view = new DataView(new ArrayBuffer(8));
  bytes.forEach((byte, index) => view.setUint8(index, byte));
  const value = view.getBigInt64(0, false);
  return value >= LIMIT || value <= -LIMIT ? nothing : just(Number(value));
};

export const utf8ToBytes = (text) => Array.from(new TextEncoder().encode(text));

export const utf8FromBytesImpl = (just) => (nothing) => (bytes) => {
  try {
    return just(new TextDecoder("utf-8", { fatal: true }).decode(Uint8Array.from(bytes)));
  } catch {
    return nothing;
  }
};
