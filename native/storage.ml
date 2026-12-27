let utf8 = true
let length = String.length
let sub = String.sub

let get text i =
  Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar text i))

let create () = Buffer.create 64
let add b cp = Buffer.add_utf_8_uchar b (Uchar.of_int cp)
let contents = Buffer.contents
