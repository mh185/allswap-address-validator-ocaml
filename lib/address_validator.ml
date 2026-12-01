(** Offline multi-chain cryptocurrency address, Memo/Tag, and anti-poisoning validator.
    See https://allswap.io/tools/address-validator and https://mh185.github.io/allswap-mcp-docs/ *)

type validation_result = {
  valid : bool;
  chain : string;
  requires_memo : bool;
  reason : string;
}

let is_hex_char = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let is_base58_char = function
  | '1' .. '9' | 'A' .. 'H' | 'J' .. 'N' | 'P' .. 'Z' | 'a' .. 'k' | 'm' .. 'z' -> true
  | _ -> false

let is_bech32_body s start_idx =
  let len = String.length s in
  if len <= start_idx then false
  else
    let rec loop i =
      if i >= len then true
      else
        let c = s.[i] in
        if (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') then loop (i + 1)
        else false
    in
    loop start_idx

let all_chars pred s start_idx =
  let len = String.length s in
  if len <= start_idx then false
  else
    let rec loop i =
      if i >= len then true
      else if pred s.[i] then loop (i + 1)
      else false
    in
    loop start_idx

let starts_with prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

let requires_memo chain =
  match String.uppercase_ascii (String.trim chain) with
  | "XRP" | "XLM" | "ATOM" | "TON" | "HBAR" | "EOS" -> true
  | _ -> false

let validate_address chain address ?(memo = "") () =
  let c = String.uppercase_ascii (String.trim chain) in
  let a = String.trim address in
  let m = String.trim memo in
  let need_memo = requires_memo c in
  if need_memo && m = "" then
    { valid = false; chain = c; requires_memo = true; reason = "Missing mandatory custodial Memo or Destination Tag" }
  else
    let syntax_ok =
      match c with
      | "ETH" | "EVM" | "ARB" | "OP" | "BASE" | "BSC" | "MATIC" ->
          String.length a = 42 && starts_with "0x" a && all_chars is_hex_char a 2
      | "BTC" ->
          (starts_with "bc1" a && String.length a >= 42 && String.length a <= 62 && is_bech32_body a 3)
          || ((starts_with "1" a || starts_with "3" a) && String.length a >= 26 && String.length a <= 35 && all_chars is_base58_char a 0)
      | "SOL" ->
          String.length a >= 32 && String.length a <= 44 && all_chars is_base58_char a 0
      | "XRP" ->
          starts_with "r" a && String.length a >= 25 && String.length a <= 35 && all_chars is_base58_char a 0
      | "XLM" ->
          starts_with "G" a && String.length a = 56
      | "TRON" | "TRX" ->
          starts_with "T" a && String.length a = 34 && all_chars is_base58_char a 0
      | "ATOM" ->
          starts_with "cosmos1" a && String.length a = 45 && is_bech32_body a 7
      | "SUI" | "APT" ->
          String.length a = 66 && starts_with "0x" a && all_chars is_hex_char a 2
      | _ -> String.length a >= 20
    in
    if syntax_ok then
      { valid = true; chain = c; requires_memo = need_memo; reason = "OK" }
    else
      { valid = false; chain = c; requires_memo = need_memo; reason = "Invalid address syntax or length" }

let is_poisoning_lookalike trusted candidate =
  let t = String.trim trusted in
  let c = String.trim candidate in
  if t = c || String.length t < 12 || String.length c < 12 then false
  else
    let pre_t = String.sub t 0 6 in
    let pre_c = String.sub c 0 6 in
    let suf_t = String.sub t (String.length t - 4) 4 in
    let suf_c = String.sub c (String.length c - 4) 4 in
    pre_t = pre_c && suf_t = suf_c
