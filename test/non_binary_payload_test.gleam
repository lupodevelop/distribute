//// A peer can send any Erlang term under a valid Subject tag. Every
//// receive path must turn a non-binary payload into a decode error.

import distribute/codec
import distribute/global
import distribute/receiver
import gleam/erlang/process
import gleeunit
import gleeunit/should
import test_helpers

pub fn main() {
  gleeunit.main()
}

@external(erlang, "gleam_stdlib", "identity")
fn forge(subject: process.Subject(BitArray)) -> process.Subject(Int)

fn send_non_binary(subject: process.Subject(BitArray)) -> Nil {
  process.send(forge(subject), 42)
}

fn assert_survives(
  subject: process.Subject(BitArray),
  handled: process.Subject(Int),
  errors: process.Subject(codec.DecodeError),
) -> Nil {
  send_non_binary(subject)
  let assert Ok(valid) = codec.encode(codec.int_encoder(), 7)
  process.send(subject, valid)

  let assert Ok(codec.InvalidBinary(_)) = process.receive(errors, 1000)
  should.equal(process.receive(handled, 1000), Ok(7))
}

pub fn local_receiver_survives_non_binary_payload_test() {
  let handled = process.new_subject()
  let errors = process.new_subject()
  let assert Ok(subject) =
    receiver.start_receiver_observed(
      Nil,
      codec.int_decoder(),
      fn(n, state) {
        process.send(handled, n)
        receiver.Continue(state)
      },
      process.send(errors, _),
    )
  assert_survives(subject, handled, errors)
}

pub fn distributed_worker_survives_non_binary_payload_test() {
  let handled = process.new_subject()
  let errors = process.new_subject()
  let assert Ok(started) =
    receiver.start_distributed_worker_observed(
      "non_binary_" <> test_helpers.unique_id(),
      Nil,
      codec.int_encoder(),
      codec.int_decoder(),
      fn(n, state) {
        process.send(handled, n)
        receiver.Continue(state)
      },
      process.send(errors, _),
      1000,
    )
  assert_survives(global.subject(started.data), handled, errors)
}

pub fn receive_typed_rejects_non_binary_payload_test() {
  let subject = process.new_subject()
  send_non_binary(subject)
  let assert Error(receiver.DecodeError(codec.InvalidBinary(_))) =
    receiver.receive_typed(subject, codec.int_decoder(), 100)
}

pub fn selecting_typed_rejects_non_binary_payload_test() {
  let subject = process.new_subject()
  send_non_binary(subject)
  let assert Ok(Error(receiver.DecodeError(codec.InvalidBinary(_)))) =
    process.new_selector()
    |> receiver.selecting_typed(subject, codec.int_decoder(), fn(r) { r })
    |> process.selector_receive(100)
}

pub fn global_receive_rejects_non_binary_payload_test() {
  let gs = global.new(codec.int_encoder(), codec.int_decoder())
  send_non_binary(global.subject(gs))
  let assert Error(codec.InvalidBinary(_)) = global.receive(gs, 100)
}

pub fn call_rejects_non_binary_reply_test() {
  let target = global.new(codec.int_encoder(), codec.int_decoder())
  let assert Error(global.CallDecodeFailed(codec.InvalidBinary(_))) =
    global.call(
      target,
      fn(reply_to) {
        send_non_binary(reply_to)
        1
      },
      codec.int_decoder(),
      100,
    )
}
