//! 确定性 fuzz-lite 回归：随机/变异源码不能 panic，只能编译失败或返回运行期错误。
//!
//! 真正的覆盖驱动 fuzz 目标见 `fuzz/fuzz_targets/compile_and_run.rs`（cargo-fuzz）；
//! 这里不依赖 nightly/外部工具，用固定种子把曾经可能触发 panic 的输入形态钉进 CI。
use std::panic::{AssertUnwindSafe, catch_unwind};

use evalit::{Environment, Script};

struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        // xorshift64*：确定、无外部依赖。
        let mut x = self.0;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.0 = x;
        x.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }

    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
}

fn try_script(source: &str) {
    let outcome = catch_unwind(AssertUnwindSafe(|| {
        if let Ok(script) = Script::compile(source, Environment::new()) {
            // 随机输入可能包含循环；用小步数预算保证一定终止。
            let _ = script.with_step_limit(2000).run_blocking();
        }
    }));
    assert!(
        outcome.is_ok(),
        "compiler/VM panicked on source: {source:?}"
    );
}

#[test]
fn random_token_streams_never_panic() {
    const TOKENS: &[&str] = &[
        "let", "x", "y", "=", "1", "0", "2", "+", "-", "*", "/", "%", "(", ")", "{", "}", "[", "]",
        ",", ";", ":", ".", "return", "if", "else", "for", "in", "..", "..=", "fn", "|", "map",
        "filter", "reduce", "pcall", "print", "true", "false", "null", "\"a\"", "'c'", "==", "!=",
        "<", ">=", "!", "&&", "||", "+=", "[]", "[1]", "length", "\n", " ",
    ];
    let mut rng = Rng(0x9E37_79B9_7F4A_7C15);
    for _ in 0..400 {
        let count = 1 + rng.below(24);
        let mut source = String::new();
        for _ in 0..count {
            source.push_str(TOKENS[rng.below(TOKENS.len())]);
            source.push(' ');
        }
        try_script(&source);
    }
}

#[test]
fn mutated_valid_sources_never_panic() {
    const CORPUS: &[&str] = &[
        "let x = 1 + 2 * 3; return x;",
        "fn fib(n) { if n <= 1 { return n; } return fib(n - 1) + fib(n - 2); } return fib(5);",
        "let a = [1, 2, 3]; return a.map(|x| { return x * 2; });",
        "let t = { x = 1 }; t.x += 2; return t.x;",
        "for i in 0..4 { if i % 2 == 0 { print(i); } } return 0;",
        "let r = pcall(|| { return 1 / 0; }); return r[0];",
        "let s = \"hello\"; return s[1..3];",
        "let a = [1, 2, 3]; return a[1..=2];",
    ];
    const CHARS: &[u8] = b"let x=1+2*3;(){}[]\"'|.,:<>!&%/-_0a \n";
    let mut rng = Rng(0xD1B5_4A32_D192_ED03);
    for _ in 0..400 {
        let base = CORPUS[rng.below(CORPUS.len())];
        let mut bytes = base.as_bytes().to_vec();
        let mutations = 1 + rng.below(4);
        for _ in 0..mutations {
            if bytes.is_empty() {
                bytes.push(b'x');
            }
            match rng.below(3) {
                0 => {
                    let idx = rng.below(bytes.len());
                    bytes.remove(idx);
                }
                1 => {
                    let idx = rng.below(bytes.len() + 1);
                    bytes.insert(idx, CHARS[rng.below(CHARS.len())]);
                }
                _ => {
                    let idx = rng.below(bytes.len());
                    bytes[idx] = CHARS[rng.below(CHARS.len())];
                }
            }
        }
        if let Ok(source) = std::str::from_utf8(&bytes) {
            try_script(source);
        }
    }
}
