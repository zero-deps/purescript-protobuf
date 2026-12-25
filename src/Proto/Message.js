"use strict"

export const isSafeInteger = Number.isSafeInteger
const decoder = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true })
export const utf8 = bytes => {
  try { return decoder.decode(bytes) } catch { return null }
}
export const subarray = bytes => start => end => bytes.subarray(start, end)
export const dictionaryObject = entries => Object.assign(Object.create(null), Object.fromEntries(entries.map(({ key, value }) => [key, value])))
