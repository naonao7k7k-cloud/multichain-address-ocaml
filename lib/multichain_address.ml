let is_hex_char c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let is_base58_char c =
  (c >= '1' && c <= '9') ||
  (c >= 'A' && c <= 'H') || (c >= 'J' && c <= 'N') || (c >= 'P' && c <= 'Z') ||
  (c >= 'a' && c <= 'k') || (c >= 'm' && c <= 'z')

let is_base32_char c =
  (c >= 'A' && c <= 'Z') || (c >= '2' && c <= '7')

let for_all_chars s pred =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else if pred s.[i] then loop (i + 1)
    else false
  in
  loop 0

let starts_with ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

let is_valid_address network addr =
  let net = String.lowercase_ascii (String.trim network) in
  let a = String.trim addr in
  let len = String.length a in
  match net with
  | "eth" | "ethereum" | "bsc" | "polygon" | "arb" | "arbitrum" | "base" | "op" | "optimism" | "evm" ->
    len = 42 && starts_with ~prefix:"0x" a && for_all_chars (String.sub a 2 40) is_hex_char
  | "btc" | "bitcoin" ->
    (starts_with ~prefix:"bc1" a && len >= 28 && len <= 65) ||
    ((len >= 26 && len <= 35) && (a.[0] = '1' || a.[0] = '3') && for_all_chars a is_base58_char)
  | "sol" | "solana" ->
    len >= 32 && len <= 44 && for_all_chars a is_base58_char
  | "trx" | "tron" ->
    len = 34 && a.[0] = 'T' && for_all_chars a is_base58_char
  | "xrp" | "ripple" ->
    len >= 25 && len <= 35 && a.[0] = 'r' && for_all_chars a is_base58_char
  | "xlm" | "stellar" ->
    len = 56 && a.[0] = 'G' && for_all_chars a is_base32_char
  | _ -> false

let is_memo_required network =
  match String.lowercase_ascii (String.trim network) with
  | "xrp" | "ripple" | "xlm" | "stellar" | "ton" | "eos" | "atom" | "cosmos" | "hbar" -> true
  | _ -> false
