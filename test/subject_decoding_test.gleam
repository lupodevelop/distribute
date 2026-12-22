import distribute/codec
import gleam/bit_array
import gleam/erlang/process.{type Subject}
import gleam/list
import gleam/string
import gleeunit
import gleeunit/should

pub fn main() {
  gleeunit.main()
}

type EtfOption {
  Compressed
}

@external(erlang, "erlang", "term_to_binary")
fn to_etf(subject: Subject(BitArray), options: List(EtfOption)) -> BitArray

@external(erlang, "distribute_ffi_utils", "create_subject")
fn tagged_subject(owner: process.Pid, tag: String) -> Subject(BitArray)

fn decode_frame(etf: BitArray) -> Result(Subject(BitArray), codec.DecodeError) {
  let len = bit_array.byte_size(etf)
  codec.decode(codec.subject_decoder(), <<len:32, etf:bits>>)
}

pub fn subject_roundtrips_with_reference_and_name_tags_test() {
  let named = tagged_subject(process.self(), string.repeat("a", 255))
  use subject <- list.each([process.new_subject(), named])
  let assert Ok(frame) = codec.encode(codec.subject_encoder(), subject)
  codec.decode(codec.subject_decoder(), frame) |> should.equal(Ok(subject))
}

pub fn compressed_subject_is_rejected_test() {
  let subject = tagged_subject(process.self(), string.repeat("a", 100_000))
  let compressed = to_etf(subject, [Compressed])
  let plain = to_etf(subject, [])
  should.be_true(bit_array.byte_size(compressed) < bit_array.byte_size(plain))

  decode_frame(plain) |> should.equal(Ok(subject))
  let assert Error(codec.DecodeFailed(_)) = decode_frame(compressed)
}

pub fn trailing_bytes_inside_subject_frame_are_rejected_test() {
  let etf = to_etf(process.new_subject(), [])
  let assert Error(codec.DecodeFailed(_)) = decode_frame(<<etf:bits, 1, 2, 3>>)
}
