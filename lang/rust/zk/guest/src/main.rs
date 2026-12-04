//! The SP1 guest: reads a [`Request`], answers it with `dilf4s-zk-cases` and commits the [`Response`]. A value that does
//! not encode, whose codec's refusal does not encode either ([`dilf4s_zk_cases::Unwirable`]), halts it with
//! [`UNWIRABLE`] and no response, rather than commit a part of it.

#![no_main]

use dilf4s_zk_cases::leaves::commit;
use dilf4s_zk_cases::{Body, Request, Response, Unwired, run};

sp1_zkvm::entrypoint!(main);

/// The exit code of a run whose refusal cannot cross ([`dilf4s_zk_cases::Unwirable`]).
pub const UNWIRABLE: u8 = 1;

/// The guest's entry point.
pub fn main() {
    let request: Request = sp1_zkvm::io::read();
    let body = match request {
        Request::Run(cases) => match run(&cases) {
            Ok(outcomes) => Body::Run(Ok(outcomes)),
            Err(e) => match Unwired::of(&e) {
                Ok(unwired) => Body::Run(Err(unwired)),
                Err(_) => sp1_zkvm::syscalls::syscall_halt(UNWIRABLE),
            },
        },
        Request::Leaves { form, leaves } => Body::Leaves(commit(form, &leaves)),
    };
    sp1_zkvm::io::commit(&Response { zkvm: cfg!(target_os = "zkvm"), body });
}
