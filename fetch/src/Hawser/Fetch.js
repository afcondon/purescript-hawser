// One request with the platform's fetch, and a time limit. Any status is an
// answer; only no answer at all (down, or slower than the limit) is not.
// Returns what cancels it.
export const exchangeImpl = (url, method, body, timeoutMs, onAnswer, onNone) => {
  const control = new AbortController();
  const timer = setTimeout(() => control.abort(), timeoutMs);
  const init = { method, signal: control.signal };
  if (body !== "") {
    init.body = body;
    init.headers = { "Content-Type": "application/json" };
  }
  fetch(url, init)
    .then((answer) => answer.text().then((text) => onAnswer({ status: answer.status, body: text })))
    .catch((error) => onNone(method + " " + url + ": " + String(error && error.message ? error.message : error)))
    .finally(() => clearTimeout(timer));
  return () => {
    clearTimeout(timer);
    control.abort();
  };
};
