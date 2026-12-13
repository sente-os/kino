let prime = Z.of_string_base 16 Srp_group.prime_hex
let generator = Z.of_int 5
let hash s = Digestif.SHA512.(to_raw_string (digest_string s))

let of_bytes s =
  String.fold_left
    (fun n c -> Z.add (Z.shift_left n 8) (Z.of_int (Char.code c)))
    Z.zero s

(* Big-endian, in as few bytes as it takes, as srptools writes a number. *)
let to_bytes n =
  let little = Z.to_bits n in
  let len = ref (String.length little) in
  while !len > 1 && Char.equal little.[!len - 1] '\000' do
    decr len
  done;
  if !len = 0 then "\000" else String.init !len (fun i -> little.[!len - 1 - i])

let width = String.length (to_bytes prime)

let pad n =
  let b = to_bytes n in
  String.make (width - String.length b) '\000' ^ b

type client = { secret : Z.t; public : Z.t }

let client ~secret =
  let secret = of_bytes secret in
  { secret; public = Z.powm generator secret prime }

let public c = to_bytes c.public

type answer = { proof : string; server_proof : string; session_key : string }

let xor a b =
  String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code b.[i])) a

let answer c ~user ~password ~salt ~server_public =
  let b = of_bytes server_public in
  if Z.equal (Z.erem b prime) Z.zero then Error `Srp_bad_server_public
  else
    let k = of_bytes (hash (to_bytes prime ^ pad generator)) in
    let u = of_bytes (hash (pad c.public ^ pad b)) in
    let x = of_bytes (hash (salt ^ hash (user ^ ":" ^ password))) in
    let base = Z.erem (Z.sub b (Z.mul k (Z.powm generator x prime))) prime in
    let s = Z.powm base (Z.add c.secret (Z.mul u x)) prime in
    let session_key = hash (to_bytes s) in
    let group =
      to_bytes
        (of_bytes (xor (hash (to_bytes prime)) (hash (to_bytes generator))))
    in
    let proof =
      hash
        (group ^ hash user ^ salt ^ to_bytes c.public ^ to_bytes b ^ session_key)
    in
    let server_proof = hash (to_bytes c.public ^ proof ^ session_key) in
    Ok { proof; server_proof; session_key }
