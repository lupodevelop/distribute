//// Erlang raises `timeout_value` when a receive waits longer than
//// 2^32 - 1 ms. Every reply below arrives late, so the wait really starts.

import distribute/codec
import distribute/global
import distribute/receiver
import distribute/registry
import gleam/erlang/process
import gleam/list
import gleeunit
import gleeunit/should
import test_helpers

const beyond_limit_ms: Int = 5_000_000_000

pub fn main() {
  gleeunit.main()
}

fn int_subject() -> global.GlobalSubject(Int) {
  global.new(codec.int_encoder(), codec.int_decoder())
}

fn send_later(subject: process.Subject(BitArray), value: Int) -> Nil {
  let assert Ok(bits) = codec.encode(codec.int_encoder(), value)
  process.spawn(fn() {
    process.sleep(30)
    process.send(subject, bits)
  })
  Nil
}

fn request(reply_to: process.Subject(BitArray)) -> Int {
  send_later(reply_to, 7)
  1
}

pub fn receive_accepts_long_timeout_test() {
  let gs = int_subject()
  send_later(global.subject(gs), 7)
  global.receive(gs, beyond_limit_ms) |> should.equal(Ok(7))
}

pub fn receive_typed_accepts_long_timeout_test() {
  let subject = process.new_subject()
  send_later(subject, 7)
  receiver.receive_typed(subject, codec.int_decoder(), beyond_limit_ms)
  |> should.equal(Ok(7))
}

pub fn call_accepts_long_timeout_test() {
  global.call(int_subject(), request, codec.int_decoder(), beyond_limit_ms)
  |> should.equal(Ok(7))
}

pub fn call_isolated_accepts_long_timeout_test() {
  global.call_isolated(
    int_subject(),
    request,
    codec.int_decoder(),
    beyond_limit_ms,
  )
  |> should.equal(Ok(7))
}

type ProcessInfoKey {
  MonitoredBy
}

@external(erlang, "erlang", "process_info")
fn process_info(
  pid: process.Pid,
  key: ProcessInfoKey,
) -> #(ProcessInfoKey, List(process.Pid))

pub fn lookup_async_accepts_long_poll_interval_test() {
  // The polling worker monitors its caller for as long as it is alive. A
  // dedicated caller has no other watchers.
  let caller =
    process.spawn_unlinked(fn() {
      registry.lookup_async(
        registry.named("long_poll_" <> test_helpers.unique_id(), codec.int()),
        process.new_subject(),
        beyond_limit_ms,
        beyond_limit_ms,
      )
      process.sleep_forever()
    })
  process.sleep(50)
  let #(_, watchers) = process_info(caller, MonitoredBy)
  process.kill(caller)
  should.equal(list.length(watchers), 1)
}
