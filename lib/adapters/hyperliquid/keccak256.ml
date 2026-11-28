let round_constants =
  [| 0x0000000000000001L
   ; 0x0000000000008082L
   ; 0x800000000000808aL
   ; 0x8000000080008000L
   ; 0x000000000000808bL
   ; 0x0000000080000001L
   ; 0x8000000080008081L
   ; 0x8000000000008009L
   ; 0x000000000000008aL
   ; 0x0000000000000088L
   ; 0x0000000080008009L
   ; 0x000000008000000aL
   ; 0x000000008000808bL
   ; 0x800000000000008bL
   ; 0x8000000000008089L
   ; 0x8000000000008003L
   ; 0x8000000000008002L
   ; 0x8000000000000080L
   ; 0x000000000000800aL
   ; 0x800000008000000aL
   ; 0x8000000080008081L
   ; 0x8000000000008080L
   ; 0x0000000080000001L
   ; 0x8000000080008008L
  |]
;;

let rotation_offsets =
  [| 0
   ; 1
   ; 62
   ; 28
   ; 27
   ; 36
   ; 44
   ; 6
   ; 55
   ; 20
   ; 3
   ; 10
   ; 43
   ; 25
   ; 39
   ; 41
   ; 45
   ; 15
   ; 21
   ; 8
   ; 18
   ; 2
   ; 61
   ; 56
   ; 14
  |]
;;

let rotate_left value count =
  match count with
  | 0 -> value
  | _ ->
    Int64.logor
      (Int64.shift_left value count)
      (Int64.shift_right_logical value (64 - count))
;;

let round state round_constant =
  let columns = Array.make 5 0L in
  let differences = Array.make 5 0L in
  let rotated = Array.make 25 0L in
  for x = 0 to 4 do
    columns.(x)
    <- Int64.logxor
         (Int64.logxor state.(x) state.(x + 5))
         (Int64.logxor (Int64.logxor state.(x + 10) state.(x + 15)) state.(x + 20))
  done;
  for x = 0 to 4 do
    differences.(x)
    <- Int64.logxor columns.((x + 4) mod 5) (rotate_left columns.((x + 1) mod 5) 1)
  done;
  for y = 0 to 4 do
    for x = 0 to 4 do
      let index = x + (5 * y) in
      let value = Int64.logxor state.(index) differences.(x) in
      let rotated_value = rotate_left value rotation_offsets.(index) in
      let new_x = y in
      let new_y = ((2 * x) + (3 * y)) mod 5 in
      rotated.(new_x + (5 * new_y)) <- rotated_value
    done
  done;
  for y = 0 to 4 do
    for x = 0 to 4 do
      let index = x + (5 * y) in
      let next = ((x + 1) mod 5) + (5 * y) in
      let after_next = ((x + 2) mod 5) + (5 * y) in
      state.(index)
      <- Int64.logxor
           rotated.(index)
           (Int64.logand (Int64.lognot rotated.(next)) rotated.(after_next))
    done
  done;
  state.(0) <- Int64.logxor state.(0) round_constant
;;

let permute state = Array.iter (round state) round_constants

let read_lane input offset =
  let rec assemble byte_index lane =
    match byte_index with
    | 8 -> lane
    | index ->
      let byte = Char.code (Bytes.get input (offset + index)) in
      let lane = Int64.logor lane (Int64.shift_left (Int64.of_int byte) (8 * index)) in
      assemble (index + 1) lane
  in
  assemble 0 0L
;;

let absorb_block state input offset =
  for lane_index = 0 to 16 do
    state.(lane_index)
    <- Int64.logxor state.(lane_index) (read_lane input (offset + (8 * lane_index)))
  done;
  permute state
;;

let digest_bytes input =
  let input_length = Bytes.length input in
  let rate = 136 in
  let padded_length = ((input_length / rate) + 1) * rate in
  let padded = Bytes.make padded_length '\000' in
  Bytes.blit input 0 padded 0 input_length;
  Bytes.set padded input_length '\001';
  Bytes.set
    padded
    (padded_length - 1)
    (Char.chr (Char.code (Bytes.get padded (padded_length - 1)) lor 0x80));
  let state = Array.make 25 0L in
  let rec absorb offset =
    match offset >= padded_length with
    | true -> ()
    | false ->
      absorb_block state padded offset;
      absorb (offset + rate)
  in
  absorb 0;
  let output = Bytes.make 32 '\000' in
  for index = 0 to 31 do
    let lane = state.(index / 8) in
    let shift = 8 * (index mod 8) in
    let byte = Int64.to_int (Int64.logand (Int64.shift_right_logical lane shift) 0xffL) in
    Bytes.set output index (Char.chr byte)
  done;
  output
;;

let digest value = digest_bytes (Bytes.of_string value) |> Bytes.to_string
