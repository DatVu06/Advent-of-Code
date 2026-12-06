# Advent of Code 2026: Rust

Open this folder in VS Code and use the rust-analyzer extension. In the
integrated terminal, run:

```powershell
cargo run
cargo test
cargo fmt
cargo clippy
```

Start editing `src/main.rs`. For separate days, add files such as
`src/bin/day01.rs` with their own `fn main()`, then run them with:

```powershell
cargo run --bin day01
```

Once you add another binary, use `cargo run --bin aoc-2026` to run
`src/main.rs`.

For Day 1 and Day 2, put the puzzle input in `src/bin/input.txt` and run
from this folder:

```powershell
cargo run --bin day02
```

To save the program's output, run `cargo run --bin day02 > src/bin/output.txt`.

On this machine, this folder has a rustup override for the Windows GNU
toolchain because the MSVC linker is unavailable. The override is local to
this folder and is not stored in the repository.
