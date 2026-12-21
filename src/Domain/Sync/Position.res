// Independent lexicographical fractional-indexing position model.
// Allows `entity.reorder` to move a single entity between any two neighbors
// without rewriting integer sortOrder across the entire list.
//
// Alphabet is strictly ASCII-ordered: "0".."9" < "A".."Z" < "a".."z" (base 62),
// so standard string comparison (`String.compare`) matches key order.

let alphabet = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
let base = 62 // String.length(alphabet)
let minDigit = 0
let maxDigit = 61
let midDigit = 31 // 'V'

let charToDigit = (ch: string): option<int> => {
  let idx = String.indexOf(alphabet, ch)
  idx >= 0 ? Some(idx) : None
}

let digitToChar = (d: int): string => String.charAt(alphabet, d)

let minChar = digitToChar(minDigit)
let defaultPosition = digitToChar(midDigit)

let isValid = (pos: string): bool => {
  let len = String.length(pos)
  if len == 0 {
    false
  } else if String.charAt(pos, len - 1) == minChar {
    // Trailing '0' is forbidden so midpoint can always be generated before any key.
    false
  } else {
    let ok = ref(true)
    for i in 0 to len - 1 {
      if ok.contents && Option.isNone(charToDigit(String.charAt(pos, i))) {
        ok := false
      }
    }
    ok.contents
  }
}

let compare = (a: string, b: string): Ordering.t => String.compare(a, b)

// Total deterministic ordering with entity ID tie-breaker so concurrent inserts
// at the exact same position converge identically across all devices.
let compareWithTieBreak = (posA: string, idA: string, posB: string, idB: string): Ordering.t => {
  let pCmp = String.compare(posA, posB)
  pCmp != Ordering.equal ? pCmp : String.compare(idA, idB)
}

// Compute a midpoint string strictly between `a` and `b` (where `a < b`).
// Precondition: if Some(s), s only uses alphabet chars and does not end with minChar.
let midpoint = (a: string, b: option<string>): result<string, string> => {
  switch b {
  | Some(bStr) if String.compare(a, bStr) != Ordering.less =>
    Error(`Invalid position bounds: "${a}" must be strictly less than "${bStr}".`)
  | _ =>
    let aLen = String.length(a)
    let bLen = b->Option.mapOr(0, String.length)
    let n = ref(0)
    let done = ref(false)
    let result = ref("")

    while !done.contents {
      let digitA = if n.contents < aLen {
        charToDigit(String.charAt(a, n.contents))->Option.getOr(minDigit)
      } else {
        minDigit
      }
      let digitB = switch b {
      | None => base
      | Some(bStr) =>
        if n.contents < bLen {
          charToDigit(String.charAt(bStr, n.contents))->Option.getOr(base)
        } else {
          base
        }
      }

      if digitA == digitB {
        result := result.contents ++ digitToChar(digitA)
        n := n.contents + 1
      } else {
        let mid = (digitA + digitB) / 2
        if mid == digitA {
          // Adjacent digits: keep digitA and recurse strictly above `a` with unbounded upper limit
          // relative to current prefix so the result stays < b.
          result := result.contents ++ digitToChar(digitA)
          let restA = if n.contents + 1 < aLen {
            String.slice(a, ~start=n.contents + 1)
          } else {
            ""
          }
          switch b {
          | None =>
            result := result.contents ++ digitToChar(midDigit)
            done := true
          | Some(bStr) =>
            let isBPrefixDone = n.contents + 1 >= bLen
            let _ = isBPrefixDone
            // If b had a higher digit at n, anything starting with result + any digit > restA is < b!
            let _ = bStr
            let tailA = restA
            let tailIdx = ref(0)
            while !done.contents {
              let tDigit = if tailIdx.contents < String.length(tailA) {
                charToDigit(String.charAt(tailA, tailIdx.contents))->Option.getOr(minDigit)
              } else {
                minDigit
              }
              let tMid = (tDigit + base) / 2
              if tMid > tDigit {
                result := result.contents ++ digitToChar(tMid)
                done := true
              } else {
                result := result.contents ++ digitToChar(tDigit)
                tailIdx := tailIdx.contents + 1
              }
            }
          }
        } else {
          result := result.contents ++ digitToChar(mid)
          done := true
        }
      }
    }

    Ok(result.contents)
  }
}

// Generate a position strictly between `before` and `after`.
let between = (before: option<string>, after: option<string>): result<string, string> =>
  switch (before, after) {
  | (None, None) => Ok(defaultPosition)
  | (Some(b), _) if !isValid(b) => Error(`Invalid lower position key "${b}".`)
  | (_, Some(a)) if !isValid(a) => Error(`Invalid upper position key "${a}".`)
  | (None, Some(a)) => midpoint("", Some(a))
  | (Some(b), None) => midpoint(b, None)
  | (Some(b), Some(a)) => midpoint(b, Some(a))
  }

// Generate `count` evenly spaced initial position keys in ascending order.
let initialList = (count: int): array<string> => {
  let out = []
  let prev = ref(None)
  for _ in 0 to count - 1 {
    switch between(prev.contents, None) {
    | Ok(pos) =>
      Array.push(out, pos)
      prev := Some(pos)
    | Error(_) => ()
    }
  }
  out
}

// Deterministic mapping from legacy integer sortOrder (>= 0) to a monotonic position string.
// Prefix encodes magnitude so lexicographical order always matches numeric order:
//   0..61     -> "a<d>"
//   62..3843  -> "b<d1><d0>"
//   etc. (length-prefixed with 'a', 'b', 'c', ...)
let fromLegacySortOrder = (sortOrder: int): string => {
  let n = (sortOrder < 0 ? 0 : sortOrder) + 1
  let digits = []
  let rem = ref(n)
  while rem.contents > 0 {
    Array.push(digits, digitToChar(mod(rem.contents, base)))
    rem := rem.contents / base
  }
  Array.reverse(digits)
  // Avoid trailing '0' by appending '1' (preserves order since '0' < '1' and next digit > '0').
  let body = Array.join(digits, "")
  let safeBody = String.endsWith(body, minChar) ? body ++ "1" : body
  // Prefix length tier: 'a' for 1 digit, 'b' for 2 digits, ...
  let tier = Array.length(digits) - 1
  let tierChar = digitToChar(36 + (tier > 25 ? 25 : tier)) // 'a'..'z'
  tierChar ++ safeBody
}
