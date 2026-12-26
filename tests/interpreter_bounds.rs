//! The Wisp interpreter is compiled Granite, so an index its own code gets wrong is a
//! trap (tests/bounds.rs), and a trap ends the actor for good. Whatever a session is
//! given, it must answer with a value or an error (ticket t-c3c26e).

use granite::compiler;
use granite::interpreter::{Checker, Interpreter, InterpreterImage};
use pack::abi::{Value, ValueType};
use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;
use std::sync::{Mutex, OnceLock};

fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
}

fn out(name: &str) -> PathBuf {
    root().join(format!(
        "target/interpreter-tests/{}/{name}",
        std::process::id()
    ))
}

fn image() -> &'static InterpreterImage {
    static IMAGE: OnceLock<InterpreterImage> = OnceLock::new();
    IMAGE.get_or_init(|| {
        let source = root().join("wisp/interpreter/evaluator.wisp");
        let wasm = compiler::compile(&source, &out("bounds"), compiler::EmitOptions::default())
            .unwrap()
            .wasm;
        InterpreterImage::load(wasm).unwrap()
    })
}

/// A Wisp form as text: an atom, or a list of forms.
#[derive(Clone)]
enum Form {
    Atom(String),
    List(Vec<Form>),
}

impl Form {
    fn show(&self, out: &mut String) {
        match self {
            Form::Atom(a) => out.push_str(a),
            Form::List(items) => {
                out.push('(');
                for (i, item) in items.iter().enumerate() {
                    if i > 0 {
                        out.push(' ');
                    }
                    item.show(out);
                }
                out.push(')');
            }
        }
    }

    fn size(&self) -> usize {
        match self {
            Form::Atom(_) => 1,
            Form::List(items) => 1 + items.iter().map(Form::size).sum::<usize>(),
        }
    }

    /// The `n`th form inside this one, itself first.
    fn at(&mut self, n: usize) -> &mut Form {
        if n == 0 {
            return self;
        }
        let Form::List(items) = self else {
            unreachable!()
        };
        let mut n = n - 1;
        for item in items {
            if n < item.size() {
                return item.at(n);
            }
            n -= item.size();
        }
        unreachable!()
    }
}

/// The forms in `text`, as far as they read.
fn forms(text: &str) -> Vec<Form> {
    let bytes = text.as_bytes();
    let mut stack = vec![Vec::new()];
    let mut at = 0;
    while at < bytes.len() {
        let start = at;
        at += 1;
        match bytes[start] {
            b' ' | b'\n' | b'\t' | b'\r' => {}
            b';' => at += bytes[at..].iter().take_while(|b| **b != b'\n').count(),
            b'(' => stack.push(Vec::new()),
            b')' => {
                if stack.len() == 1 {
                    return Vec::new();
                }
                let done = stack.pop().unwrap();
                stack.last_mut().unwrap().push(Form::List(done));
            }
            quote => {
                if quote == b'"' {
                    while at < bytes.len() && bytes[at] != b'"' {
                        at += if bytes[at] == b'\\' { 2 } else { 1 };
                    }
                    at += 1;
                } else {
                    at += bytes[at..]
                        .iter()
                        .take_while(|b| !b" \n\t\r();\"".contains(b))
                        .count();
                }
                let Some(atom) = text.get(start..at) else {
                    return Vec::new();
                };
                stack.last_mut().unwrap().push(Form::Atom(atom.into()));
            }
        }
    }
    if stack.len() == 1 {
        stack.pop().unwrap()
    } else {
        Vec::new()
    }
}

/// The string literals in Rust or Wisp source.
fn literals(text: &str) -> Vec<String> {
    let mut found = Vec::new();
    for raw in text.split("r#\"").skip(1) {
        found.push(raw.split("\"#").next().unwrap().to_string());
    }
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        if c != '"' {
            continue;
        }
        let mut literal = String::new();
        while let Some(c) = chars.next() {
            match c {
                '"' => break,
                '\\' => match chars.next() {
                    Some('n') => literal.push('\n'),
                    Some('\n') | None => {}
                    Some(c) => literal.push(c),
                },
                c => literal.push(c),
            }
        }
        found.push(literal);
    }
    found
}

fn read_all(dir: &str, matches: impl Fn(&str) -> bool) -> Vec<String> {
    let mut paths: Vec<_> = std::fs::read_dir(root().join(dir))
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p: &PathBuf| matches(p.file_name().and_then(|n| n.to_str()).unwrap_or("")))
        .collect();
    paths.sort();
    let read = |p: &PathBuf| std::fs::read_to_string(p).unwrap();
    paths.iter().map(read).collect()
}

struct Rng(u64);
impl Rng {
    fn below(&mut self, n: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 % n as u64) as usize
    }
    fn pick<'a, T>(&mut self, from: &'a [T]) -> &'a T {
        &from[self.below(from.len())]
    }
}

const ODD: &[&str] = &[
    "()",
    "(())",
    "x",
    "(x)",
    "(x y)",
    "0",
    "-1",
    "1",
    "2147483647",
    "-2147483648",
    "5000000000",
    "1.5",
    "\"\"",
    "\"abc\"",
    "true",
    "nil",
    "'()",
    "'(1 2)",
    "(list)",
    "(list 1 2)",
    "(list-new u8)",
    "(list-push (list-new u8) (u8 7))",
    "(vector 1 2)",
    "(vector)",
    ":",
    "->",
    "...",
    "_",
    "s32",
    "string",
    "(list s32)",
    "(list)",
    "(option)",
    "(x : s32)",
    "(x s32)",
    "else",
    "'x",
    "`(1 ,x)",
    "`,@x",
    "car",
    "(lambda (x) x)",
    "(hash-map)",
    "(some 1)",
    "(none)",
    "(ok 1)",
    "(err \"e\")",
    "(tuple 1 2)",
    "+",
    "-",
    "+s64",
    "s64",
    "u64",
    "-s64",
    "#t",
];

fn mutate(rng: &mut Rng, form: &mut Form, pool: &[Form]) {
    let n = rng.below(form.size());
    let replacement = match rng.below(4) {
        0 => rng.pick(pool).clone(),
        _ => Form::Atom(rng.pick(ODD).to_string()),
    };
    let node = form.at(n);
    match (rng.below(5), node) {
        (0, node) => *node = replacement,
        (1, Form::List(items)) if !items.is_empty() => {
            items.remove(rng.below(items.len()));
        }
        (2, Form::List(items)) if !items.is_empty() => items.truncate(rng.below(items.len())),
        (3, Form::List(items)) => items.insert(rng.below(items.len() + 1), replacement),
        (4, Form::List(items)) if items.len() > 1 => {
            let (a, b) = (rng.below(items.len()), rng.below(items.len()));
            items.swap(a, b);
        }
        (_, node) => *node = replacement,
    }
}

/// Wire values of every kind `unmarshal` reads. The Result and Map kinds matter most:
/// their bytes can say things no Wisp value does.
fn wire_values() -> Vec<Vec<u8>> {
    let text = |s: &str| Value::String(s.into());
    let result = |value| Value::Result {
        ok_type: ValueType::S32,
        err_type: ValueType::String,
        value,
    };
    let list = |elem_type, items| Value::List { elem_type, items };
    [
        Value::Tuple(vec![Value::S32(1), text("x"), Value::Bool(true)]),
        result(Ok(Box::new(Value::S32(1)))),
        result(Err(Box::new(text("no")))),
        Value::Option {
            inner_type: ValueType::S32,
            value: Some(Box::new(Value::S32(7))),
        },
        list(ValueType::U8, vec![Value::U8(1), Value::U8(2)]),
        list(
            ValueType::Tuple(vec![ValueType::S32, ValueType::String]),
            vec![Value::Tuple(vec![Value::S32(1), text("a")])],
        ),
        list(
            ValueType::Option(Box::new(ValueType::List(Box::new(ValueType::S32)))),
            vec![],
        ),
        Value::Record {
            type_name: "rec".into(),
            fields: vec![("a".into(), Value::S32(1)), ("b".into(), text("b"))],
        },
        Value::Variant {
            type_name: "shape".into(),
            case_name: "circle".into(),
            tag: 0,
            payload: vec![Value::S32(3)],
        },
    ]
    .iter()
    .map(|v| pack::encode(v).unwrap())
    .collect()
}

/// `result<s32, string>`, saying ok or err but holding no payload.
fn empty_result(tag: u8) -> Vec<u8> {
    let mut bytes = b"CGRF".to_vec();
    bytes.extend([3, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0]); // version, flags, 1 node, root 0
    bytes.extend([0x14, 0, 0, 0, 7, 0, 0, 0]); // a Result node, 7 bytes
    bytes.extend([2, 6, tag, 0, 0, 0, 0]); // s32, string, the tag, no payload
    bytes
}

/// An empty `list<map<s32, string>>`.
fn list_of_maps() -> Vec<u8> {
    let mut bytes = b"CGRF".to_vec();
    bytes.extend([3, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0]);
    bytes.extend([7, 0, 0, 0, 7, 0, 0, 0]); // a List node, 7 bytes
    bytes.extend([7 + 15, 2, 6, 0, 0, 0, 0]); // map, s32, string, no items
    bytes
}

/// `(define v (unmarshal ...))` of these bytes, after their length as `marshal` writes it.
fn arrives(bytes: &[u8]) -> String {
    let len = (bytes.len() as u32).to_le_bytes();
    let bytes = len.iter().chain(bytes);
    let bytes: String = bytes.map(|b| format!("\\x{b:02x}")).collect();
    format!("(define v (unmarshal (string->bytes \"{bytes}\")))")
}

/// What a program does with a value that arrived.
const USES: &[&str] = &[
    "v",
    "(match v ((ok x) x) ((err e) e))",
    "(match v ((some x) x) ((none) 0))",
    "(match v ((rec a b) b))",
    "(match v ((circle a) a) ((blank) 0))",
    "(rec.a v)",
    "(unmarshal (marshal v))",
    "(unmarshal (marshal (list v v)))",
    "(equal? v v)",
    "(let (m (hash-map)) (map-set! m v 1))",
    "(list-get v 0)",
    "(list-push v v)",
    "(car v)",
    "(cdr v)",
    "(string->bytes v)",
    "(bytes->string v)",
    "(take v)",
];

/// A module whose contracts look inside what it is passed.
const TAKES: &str = "(module m (provide (contract-out (take (-> (or (result s32 string) \
    (option s32) (list s32) (tuple s32 string)) s32)))) (define (take v) 1))";

fn session(image: &InterpreterImage) -> Interpreter {
    let mut s = image.session().unwrap();
    for setup in [
        "(define x 1)",
        "(record rec (a s32) (b string))",
        "(variant shape (circle s32) (blank))",
        "(define-syntax twice (syntax-rules () ((_ e) (begin e e))))",
        "(trait (Show T) (fn show-it ((v T)) string))",
        TAKES,
        "(require m)",
        "(step-limit 3000)",
    ] {
        let answer = s.evaluate(setup).unwrap();
        assert!(!answer.starts_with("error"), "{setup}: {answer}");
    }
    s
}

/// The trap's innermost functions, or None for running out of memory, which any program
/// can do and is not an index.
fn trap_site(error: &anyhow::Error) -> Option<String> {
    let trace = format!("{error:?}");
    if trace.contains("__granite_out_of_memory") {
        return None;
    }
    let frames: Vec<&str> = trace
        .lines()
        .filter_map(|l| l.split_once('!').map(|(_, f)| f))
        .take(3)
        .collect();
    Some(if frames.is_empty() {
        trace
    } else {
        frames.join(" < ")
    })
}

/// Run `worker` on 8 threads, each with its own random numbers, and fail with the
/// shortest input found for each place that trapped.
fn no_traps(worker: impl Fn(&mut Rng, &mut dyn FnMut(&anyhow::Error, &str)) + Sync) {
    let seed: u64 = std::env::var("WISP_FUZZ_SEED").map_or(1, |n| n.parse().unwrap());
    let traps = Mutex::new(BTreeMap::<String, String>::new());
    std::thread::scope(|scope| {
        for t in 0..THREADS as u64 {
            let (worker, traps) = (&worker, &traps);
            scope.spawn(move || {
                let mut rng = Rng(0x9E37_79B9_7F4A_7C15 ^ (seed << 32 | (t + 1) << 8));
                worker(&mut rng, &mut |error, source| {
                    if let Some(site) = trap_site(error) {
                        let mut traps = traps.lock().unwrap();
                        let shortest = traps.entry(site).or_insert_with(|| source.into());
                        if source.len() < shortest.len() {
                            *shortest = source.into();
                        }
                    }
                });
            });
        }
    });
    let traps = traps.into_inner().unwrap();
    let report: String = traps
        .iter()
        .map(|(site, source)| format!("\n{site}\n    {source}"))
        .collect();
    assert!(traps.is_empty(), "{} trap sites:{report}", traps.len());
}

const THREADS: usize = 8;

/// Inputs per test. WISP_FUZZ_RUNS and WISP_FUZZ_SEED search further.
fn runs(default: usize) -> usize {
    std::env::var("WISP_FUZZ_RUNS").map_or(default, |n| n.parse().unwrap()) / THREADS
}

/// Source from the standard library and from the tests' own strings.
fn seeds() -> Vec<Form> {
    let mut seeds: Vec<Form> = Vec::new();
    for text in read_all("wisp/std", |n| n.ends_with(".wisp")) {
        seeds.extend(forms(&text));
    }
    for text in read_all("tests", |n| {
        n.ends_with(".rs") && (n.starts_with("interpreter") || n.starts_with("wisp_"))
    }) {
        seeds.extend(literals(&text).iter().flat_map(|l| forms(l)));
    }
    seeds.retain(|f| matches!(f, Form::List(_)) && f.size() < 200);
    assert!(seeds.len() > 1000, "{} seeds", seeds.len());
    seeds
}

/// A valid form with a few mistakes in it, and sometimes a few in its text.
fn mangled(rng: &mut Rng, seeds: &[Form]) -> String {
    let mut form = rng.pick(seeds).clone();
    for _ in 0..1 + rng.below(3) {
        mutate(rng, &mut form, seeds);
    }
    let mut source = String::new();
    form.show(&mut source);
    if rng.below(4) == 0 {
        let mut chars: Vec<char> = source.chars().collect();
        for _ in 0..1 + rng.below(3) {
            let at = rng.below(chars.len().max(1));
            match rng.below(3) {
                0 => chars.truncate(at),
                1 if at < chars.len() => drop(chars.remove(at)),
                _ => chars.insert(
                    at,
                    *rng.pick(&['(', ')', '"', '\\', '#', '\'', ',', '`', ';', 'x']),
                ),
            }
        }
        source = chars.into_iter().collect();
    }
    source
}

#[test]
fn malformed_source_is_an_error_not_a_trap() {
    let runs = runs(16_000);
    let image = image();
    let seeds = seeds();
    // Every name the interpreter compares with, called with odd arguments.
    let names: BTreeSet<String> = read_all("wisp/interpreter", |n| n.ends_with(".wisp"))
        .iter()
        .flat_map(|text| literals(text))
        .filter(|l| {
            !l.is_empty()
                && l.len() < 30
                && l.bytes()
                    .all(|b| b.is_ascii_graphic() && !b"()\";'`,".contains(&b))
        })
        .collect();
    let names: Vec<String> = names.into_iter().collect();
    no_traps(|rng, trapped| {
        let mut s = session(image);
        for run in 0..runs {
            if run % 50 == 49 {
                s = session(image);
            }
            let source = if run % 2 == 0 {
                let mut call = format!("({}", rng.pick(&names));
                for _ in 0..rng.below(5) {
                    call.push(' ');
                    call += *rng.pick(ODD);
                }
                call + ")"
            } else {
                mangled(rng, &seeds)
            };
            if let Err(e) = s.evaluate(&source) {
                trapped(&e, &source);
                s = session(image);
            }
        }
    });
}

#[test]
fn malformed_source_does_not_trap_the_checker() {
    let runs = runs(8_000);
    let source = root().join("wisp/interpreter/check.wisp");
    let wasm = compiler::compile(&source, &out("check"), compiler::EmitOptions::default())
        .unwrap()
        .wasm;
    let checker = Checker::from_wasm(&std::fs::read(wasm).unwrap()).unwrap();
    let seeds = seeds();
    no_traps(|rng, trapped| {
        for _ in 0..runs {
            let source = mangled(rng, &seeds);
            if let Err(e) = checker.check(&source) {
                trapped(&e, &source);
            }
        }
    });
}

#[test]
fn malformed_wire_values_do_not_trap() {
    let runs = runs(8_000);
    let image = image();
    let mut valid = wire_values();
    valid.extend([empty_result(0), empty_result(1), list_of_maps()]);
    no_traps(|rng, trapped| {
        let mut s = session(image);
        for run in 0..runs / 4 {
            if run % 50 == 49 {
                s = session(image);
            }
            let mut bytes = rng.pick(&valid).clone();
            for _ in 0..rng.below(4) {
                let at = 4 + rng.below(bytes.len() - 4);
                bytes[at] = match rng.below(3) {
                    0 => rng.below(256) as u8,
                    1 => rng.below(24) as u8,
                    _ => bytes[at].wrapping_add(1),
                };
            }
            let arrives = arrives(&bytes);
            for source in [
                arrives.as_str(),
                *rng.pick(USES),
                *rng.pick(USES),
                *rng.pick(USES),
            ] {
                if let Err(e) = s.evaluate(source) {
                    trapped(&e, &format!("{arrives} {source}"));
                    s = session(image);
                    break;
                }
            }
        }
    });
}

/// The places the searches above found, each once: these read outside a list before
/// compiled code checked its bounds.
#[test]
fn inputs_that_read_out_of_bounds() {
    let image = image();
    let mut s = session(image);
    for entry in ["0", "()", "(f)"] {
        assert_eq!(
            s.evaluate(&format!(
                "(module bad (provide (contract-out {entry})) (define f 1))"
            ))
            .unwrap(),
            "error: in (provide ...): contract-out expects (name contract) entries",
            "{entry}"
        );
    }
    for tag in [0, 1] {
        s.evaluate(&arrives(&empty_result(tag))).unwrap();
        for using in [
            "v",
            "(match v ((ok x) x) ((err e) e))",
            "(unmarshal (marshal v))",
        ] {
            let answer = s.evaluate(using).unwrap();
            assert!(
                answer.contains("a result has no payload"),
                "{using}: {answer}"
            );
        }
    }
    s.evaluate(&arrives(&list_of_maps())).unwrap();
    let len = [list_of_maps().len() as u8, 0, 0, 0];
    let bytes = [&len[..], &list_of_maps()].concat();
    let shown: Vec<String> = bytes.iter().map(|b| format!("#<u8 {b}>")).collect();
    assert_eq!(
        s.evaluate("(marshal v)").unwrap(),
        format!("#<list u8 ({})>", shown.join(" ")),
        "it goes out as it came in"
    );
}
