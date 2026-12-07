//! The crypto verbs through a real daemon: sha256 and ed25519 against published
//! vectors, and the key directory `[keys]` configures.

use std::net::TcpListener;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");

// RFC 8032 section 7.1, test 1 (over the empty message).
const SEED: &str = "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60";
const PUBLIC: &str = "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a";
const SIGNATURE: &str = "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b";

/// A daemon on a free port with `--config config`, killed when dropped.
struct Daemon {
    child: Child,
    port: u16,
}

impl Daemon {
    fn start(work: &Path, config: &Path) -> Self {
        let port = TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        let child = Command::new(BIN)
            .args(["-p", &port.to_string(), "--config"])
            .arg(config)
            .arg("serve")
            .current_dir(work)
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .spawn()
            .unwrap();
        let daemon = Self { child, port };
        let deadline = Instant::now() + Duration::from_secs(60);
        while !daemon.cli(&["status"]).status.success() {
            assert!(Instant::now() < deadline, "daemon did not come up");
            std::thread::sleep(Duration::from_millis(200));
        }
        daemon
    }

    fn cli(&self, args: &[&str]) -> Output {
        Command::new(BIN)
            .args(["-p", &self.port.to_string()])
            .args(args)
            .output()
            .unwrap()
    }

    /// A new session, and a function evaluating a form in it.
    fn session(&self) -> impl Fn(&str) -> String + '_ {
        let new = self.cli(&["new", "crypto"]);
        assert!(new.status.success(), "{}", text(&new.stderr));
        let id = text(&new.stdout);
        move |form| {
            let out = self.cli(&["eval", &id, form]);
            assert!(out.status.success(), "{form}: {}", text(&out.stderr));
            text(&out.stdout)
        }
    }
}

impl Drop for Daemon {
    fn drop(&mut self) {
        let _ = self.cli(&["down"]);
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).trim().to_string()
}

fn workdir(name: &str) -> PathBuf {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("target/crypto-test")
        .join(format!("{name}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(&root).unwrap();
    root
}

fn mode(path: &Path) -> u32 {
    std::fs::metadata(path).unwrap().permissions().mode() & 0o777
}

/// Flip the lowest bit of the hex digit at `at`.
fn flipped(hex: &str, at: usize) -> String {
    let digit = u8::from_str_radix(&hex[at..=at], 16).unwrap() ^ 1;
    format!("{}{digit:x}{}", &hex[..at], &hex[at + 1..])
}

#[test]
fn keys_sign_and_verify_with_a_configured_directory() {
    let root = workdir("keys");
    let dir = root.join("state/keys");
    let config = root.join("config.toml");
    std::fs::write(&config, format!("[keys]\ndir = {:?}\n", dir)).unwrap();
    let daemon = Daemon::start(&root, &config);
    let eval = daemon.session();

    // The directory appears with the first key.
    assert_eq!(
        eval("(key-list)"),
        "(ok (list string) string #<list string ()>)"
    );

    // key-new: a 0600 file in a 0700 directory, holding a 32-byte hex seed.
    let new = eval("(match (key-new \"author.1\") ((ok v) v) ((err e) e))");
    assert_eq!(new.len(), 64, "{new}");
    assert!(new.bytes().all(|b| b.is_ascii_hexdigit()), "{new}");
    let file = dir.join("author.1.key");
    assert_eq!(mode(&dir), 0o700);
    assert_eq!(mode(&file), 0o600);
    assert_eq!(std::fs::read_to_string(&file).unwrap().len(), 64);
    assert_eq!(
        std::fs::read_dir(&dir).unwrap().count(),
        1,
        "temporary file left"
    );

    // It refuses a duplicate, and the key survives the attempt.
    let seed = std::fs::read_to_string(&file).unwrap();
    assert!(eval("(key-new \"author.1\")").contains("key 'author.1' exists"));
    assert_eq!(std::fs::read_to_string(&file).unwrap(), seed);

    // Bad names, which make no files anywhere.
    for name in ["../x", "a/b", "", &"n".repeat(65)] {
        let got = eval(&format!("(key-new \"{name}\")"));
        assert!(got.contains("bad key name"), "{name}: {got}");
    }
    assert!(eval("(key-public \"../x\")").contains("bad key name"));
    assert!(eval("(sign \"a/b\" \"m\")").contains("bad key name"));
    assert!(!root.join("state/x.key").exists());
    assert_eq!(std::fs::read_dir(&dir).unwrap().count(), 1);

    // A new key's signature checks out, and no output carries the seed.
    let signed = eval("(match (sign \"author.1\" \"event\") ((ok v) v) ((err e) e))");
    assert_eq!(signed.len(), 128, "{signed}");
    assert_eq!(
        eval(&format!("(verify \"{new}\" \"{signed}\" \"event\")")),
        "true"
    );
    assert_eq!(
        eval(&format!(
            "(verify \"{new}\" \"{signed}\" (string->bytes \"event\"))"
        )),
        "true"
    );
    assert_eq!(
        eval(&format!("(verify \"{new}\" \"{signed}\" \"other\")")),
        "false"
    );
    for output in [&new, &signed] {
        assert!(!output.contains(seed.as_str()));
    }

    // RFC 8032 test 1, from a key file put there by hand.
    std::fs::write(dir.join("rfc.key"), format!("{SEED}\n")).unwrap();
    let got = eval("(key-public \"rfc\")");
    assert!(got.contains(&format!("\"{PUBLIC}\"")), "{got}");
    let got = eval("(sign \"rfc\" \"\")");
    assert!(got.contains(&format!("\"{SIGNATURE}\"")), "{got}");
    let got = eval("(sign \"rfc\" (string->bytes \"\"))");
    assert!(got.contains(&format!("\"{SIGNATURE}\"")), "{got}");
    assert_eq!(eval("(key-list)").matches('"').count(), 4);
    let list = eval("(key-list)");
    assert!(list.find("\"author.1\"") < list.find("\"rfc\""), "{list}");

    // Not a key: a missing one, a damaged one, a file of another kind.
    assert!(eval("(key-public \"gone\")").contains("no key named 'gone'"));
    assert!(eval("(sign \"gone\" \"m\")").contains("no key named 'gone'"));
    std::fs::write(dir.join("bad.key"), "not hex").unwrap();
    assert!(eval("(sign \"bad\" \"m\")").contains("not a 32-byte hex seed"));
    std::fs::remove_file(dir.join("bad.key")).unwrap();
    std::fs::write(dir.join("notes.txt"), "").unwrap();
    assert!(!eval("(key-list)").contains("notes"));
}

#[test]
fn hashing_and_verifying_need_no_keys() {
    let root = workdir("no-keys");
    let config = root.join("config.toml");
    std::fs::write(&config, "").unwrap();
    let daemon = Daemon::start(&root, &config);
    let eval = daemon.session();

    // FIPS 180-2.
    let empty = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
    let abc = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    assert_eq!(eval("(sha256 \"\")"), empty);
    assert_eq!(eval("(sha256 \"abc\")"), abc);
    assert_eq!(eval("(sha256 (string->bytes \"\"))"), empty);
    assert_eq!(eval("(sha256 (string->bytes \"abc\"))"), abc);

    // Every byte value crosses unchanged, not as UTF-8 text.
    let got = eval("(sha256 (string->bytes \"\\xFF\"))");
    let wrapped = eval("(sha256 \"\\xFF\")");
    assert_eq!(got, wrapped);
    assert_eq!(
        got,
        "a8100ae6aa1940d0b663bb31cd466142ebbdbd5187131b92d93818987832eb89"
    );

    // RFC 8032 test 1: accepted, then each way of being wrong.
    let verify = |public: &str, signature: &str| {
        eval(&format!("(verify \"{public}\" \"{signature}\" \"\")"))
    };
    assert_eq!(verify(PUBLIC, SIGNATURE), "true");
    assert_eq!(verify(PUBLIC, &flipped(SIGNATURE, 0)), "false");
    assert_eq!(verify(PUBLIC, &flipped(SIGNATURE, 127)), "false");
    assert_eq!(
        eval(&format!("(verify \"{PUBLIC}\" \"{SIGNATURE}\" \"x\")")),
        "false"
    );
    // Wrong key: RFC 8032 test 2's public key.
    let other = "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c";
    assert_eq!(verify(other, SIGNATURE), "false");
    // Bad hex: not digits, odd length, too short, too long, empty.
    let not_digits = format!("zz{}", &SIGNATURE[2..]);
    for signature in [&not_digits, &SIGNATURE[1..], &SIGNATURE[..126], ""] {
        assert_eq!(verify(PUBLIC, signature), "false", "{signature}");
    }
    assert_eq!(verify(&format!("{PUBLIC}00"), SIGNATURE), "false");
    assert_eq!(verify(&format!("zz{}", &PUBLIC[2..]), SIGNATURE), "false");
    assert_eq!(verify("", SIGNATURE), "false");
    // It is a boolean `if` takes.
    assert_eq!(
        eval(&format!(
            "(if (verify \"{PUBLIC}\" \"{SIGNATURE}\" \"\") 1 2)"
        )),
        "1"
    );

    // No [keys] section.
    for form in [
        "(key-new \"a\")",
        "(key-public \"a\")",
        "(key-list)",
        "(sign \"a\" \"m\")",
    ] {
        let got = eval(form);
        assert!(got.starts_with("(err "), "{form}: {got}");
        assert!(got.contains("no key directory configured"), "{form}: {got}");
    }

    // Arguments of the wrong kind fail before reaching the host.
    let out = daemon.cli(&["eval", "crypto", "(sha256 1)"]);
    assert!(text(&out.stderr).contains("sha256 expects"), "{out:?}");

    let help = eval("(help)");
    for verb in [
        "crypto:",
        "(sha256",
        "(key-new",
        "(key-public",
        "(key-list",
        "(sign",
        "(verify",
    ] {
        assert!(help.contains(verb), "{verb} not in (help)");
    }
}

/// The bytes in a printed `#<list u8 (#<u8 1> #<u8 2> ...)>`: the first 64, as
/// many as the printer shows.
fn printed_bytes(printed: &str) -> Vec<u8> {
    printed
        .split("#<u8 ")
        .skip(1)
        .map(|item| item.split('>').next().unwrap().parse().unwrap())
        .collect()
}

// A PKCS#8 PEM P-256 key from `openssl genpkey -algorithm EC -pkeyopt
// ec_paramgen_curve:P-256`, the format chat-push wrote vapid.pem in, and its
// public key as `openssl pkey -pubout` gives it, base64url.
const VAPID_PEM: &str = "-----BEGIN PRIVATE KEY-----
MIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgCTnwKoB7DF7+1jjj
O2ORjdy2h8D0o5/7uBVjSNwaeRChRANCAASo4xK0S/lzMAAbghFKZ8DRxVA29JfZ
o8JVXCM2ujdLxglu4NRUURIzlXWTwxCN/OtayyUSHcfp+K1G7/MAUqkX
-----END PRIVATE KEY-----
";
const VAPID_PUBLIC: &str =
    "BKjjErRL-XMwABuCEUpnwNHFUDb0l9mjwlVcIza6N0vGCW7g1FRREjOVdZPDEI3861rLJRIdx-n4rUbv8wBSqRc";

#[test]
fn web_push_sealed_boxes_and_passwords() {
    let root = workdir("push-seal-scrypt");
    let dir = root.join("state/keys");
    let config = root.join("config.toml");
    std::fs::write(&config, format!("[keys]\ndir = {:?}\n", dir)).unwrap();
    let daemon = Daemon::start(&root, &config);
    let eval = daemon.session();
    let ok = |form: &str| eval(&format!("(match {form} ((ok v) v) ((err e) e))"));

    // p256 keys: a new one is a 0600 PEM; an existing PEM copied in works.
    let public = ok("(p256-key-new \"push\")");
    assert_eq!(public.len(), 87, "{public}");
    assert!(public.starts_with('B'), "{public}");
    let file = dir.join("push.p256");
    assert_eq!(mode(&file), 0o600);
    let pem = std::fs::read_to_string(&file).unwrap();
    assert!(pem.starts_with("-----BEGIN PRIVATE KEY-----\n"), "{pem}");
    assert_eq!(ok("(p256-public \"push\")"), public);
    assert!(eval("(p256-key-new \"push\")").contains("p256 key 'push' exists"));
    assert_eq!(std::fs::read_to_string(&file).unwrap(), pem);
    assert!(eval("(p256-key-new \"../x\")").contains("bad key name"));
    assert!(eval("(p256-public \"gone\")").contains("no p256 key named 'gone'"));
    std::fs::write(dir.join("vapid.p256"), VAPID_PEM).unwrap();
    assert_eq!(ok("(p256-public \"vapid\")"), VAPID_PUBLIC);
    std::fs::write(dir.join("bad.p256"), "not a pem").unwrap();
    assert!(eval("(p256-public \"bad\")").contains("not a PKCS#8 PEM P-256 key"));

    let header =
        ok("(vapid-header \"vapid\" \"https://push.example.net\" \"https://colinrozzi.com\")");
    assert!(header.starts_with("vapid t=eyJ"), "{header}");
    assert!(header.ends_with(&format!(", k={VAPID_PUBLIC}")), "{header}");
    assert_eq!(header.matches('.').count(), 2, "{header}");
    assert!(eval("(vapid-header \"gone\" \"a\" \"b\")").contains("no p256 key named 'gone'"));

    // RFC 8291's subscription keys: one record, the header, a fresh salt and
    // ephemeral key each call. The unit tests decrypt it.
    let p256dh =
        "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4";
    let auth = "BTBZMqHH6r4Tts7J_aSIgg";
    eval(&format!(
        "(define one (match (webpush-encrypt \"{p256dh}\" \"{auth}\" \"hi\") ((ok v) v)))"
    ));
    eval(&format!(
        "(define two (match (webpush-encrypt \"{p256dh}\" \"{auth}\" (string->bytes \"hi\")) ((ok v) v)))"
    ));
    assert_eq!(eval("(list-len one)"), (86 + 2 + 17).to_string());
    assert_eq!(eval("(list-len two)"), (86 + 2 + 17).to_string());
    let (one, two) = (printed_bytes(&eval("one")), printed_bytes(&eval("two")));
    assert_eq!(one[16..22], [0, 0, 16, 0, 65, 4]);
    assert_ne!(one[..16], two[..16], "same salt");
    assert_ne!(one[22..64], two[22..64], "same ephemeral key");
    let got = eval(&format!("(webpush-encrypt \"{p256dh}\" \"AAAA\" \"hi\")"));
    assert!(got.contains("auth is not 16 bytes"), "{got}");
    let got = eval(&format!("(webpush-encrypt \"!\" \"{auth}\" \"hi\")"));
    assert!(got.contains("p256dh is not base64url"), "{got}");

    // Sealed boxes, to RFC 7748's Bob from a key file put there by hand.
    std::fs::write(
        dir.join("bob.x25519"),
        "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb\n",
    )
    .unwrap();
    let bob = "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f";
    assert_eq!(ok("(x25519-public \"bob\")"), bob);
    eval(&format!(
        "(define box (match (seal \"{bob}\" \"for bob\") ((ok v) v)))"
    ));
    assert_eq!(printed_bytes(&eval("box")).len(), 32 + 7 + 16);
    assert_eq!(
        ok("(open \"bob\" box)"),
        eval("(string->bytes \"for bob\")")
    );
    let other = ok("(x25519-key-new \"other\")");
    assert_eq!(other.len(), 64, "{other}");
    assert_eq!(mode(&dir.join("other.x25519")), 0o600);
    assert_eq!(ok("(x25519-public \"other\")"), other);
    assert!(eval("(x25519-key-new \"other\")").contains("x25519 key 'other' exists"));
    assert_eq!(
        eval("(open \"other\" box)"),
        "(err (list u8) string \"cannot open\")"
    );
    assert_eq!(
        eval("(open \"bob\" \"short\")"),
        "(err (list u8) string \"cannot open\")"
    );
    assert!(eval("(open \"gone\" box)").contains("no x25519 key named 'gone'"));
    assert!(eval("(seal \"zz\" \"m\")").contains("not a 32-byte hex public key"));
    let back = ok(&format!(
        "(open \"other\" (match (seal \"{other}\" (string->bytes \"\\xFF\\x00\")) ((ok v) v)))"
    ));
    assert_eq!(printed_bytes(&back), [255, 0]);

    // Passwords. RFC 7914's vector as a line has a 14-byte salt, which granite-crypto
    // refuses (a line needs 16, as auth-helper and scrypt-hash write; 0305): false even
    // with the right password. The vectors themselves are granite-crypto's tests.
    let rfc = "scrypt$16384$8$1$536f6469756d43686c6f72696465$7023bdcb3afd7348461c06cd81fd38ebfda8fbba904f8e3ea9b543f6545da1f2";
    assert_eq!(
        eval(&format!("(scrypt-check \"pleaseletmein\" \"{rfc}\")")),
        "false"
    );
    let line = ok("(scrypt-hash \"hunter2hunter2\")");
    assert!(line.starts_with("scrypt$32768$8$1$"), "{line}");
    assert_eq!(
        line.split('$').nth(4).map(str::len),
        Some(32),
        "a 16-byte salt"
    );
    assert_ne!(
        line,
        ok("(scrypt-hash \"hunter2hunter2\")"),
        "a fresh salt each time"
    );
    assert_eq!(
        eval(&format!("(scrypt-check \"hunter2hunter2\" \"{line}\")")),
        "true"
    );
    assert_eq!(
        eval(&format!(
            "(scrypt-check (string->bytes \"hunter2hunter2\") \"{line}\")"
        )),
        "true"
    );
    assert_eq!(
        eval(&format!("(scrypt-check \"hunter2hunter3\" \"{line}\")")),
        "false"
    );
    let costly = format!("scrypt$262144$8$1$00${}", "00".repeat(32));
    assert_eq!(eval(&format!("(scrypt-check \"x\" \"{costly}\")")), "false");

    // key-list is the signing keys only; no output carries a private key.
    assert_eq!(
        eval("(key-list)"),
        "(ok (list string) string #<list string ()>)"
    );
    let pem_body = pem.lines().nth(1).unwrap();
    for output in [&public, &header, &other] {
        assert!(!output.contains(pem_body));
    }

    // Arguments of the wrong kind fail before reaching the host.
    for (form, want) in [
        ("(seal 1 \"m\")", "seal expects"),
        ("(open \"bob\")", "open expects"),
        ("(webpush-encrypt \"a\" \"b\")", "webpush-encrypt expects"),
        ("(vapid-header \"a\" \"b\" 3)", "vapid-header expects"),
        ("(scrypt-check \"pw\")", "scrypt-check expects"),
        ("(scrypt-hash 1)", "scrypt-hash expects"),
        ("(p256-key-new)", "p256-key-new expects"),
        ("(x25519-public 1)", "x25519-public expects"),
    ] {
        let out = daemon.cli(&["eval", "crypto", form]);
        assert!(text(&out.stderr).contains(want), "{form}: {out:?}");
    }
    let help = eval("(help)");
    for verb in [
        "(p256-key-new",
        "(p256-public",
        "(vapid-header",
        "(webpush-encrypt",
        "(x25519-key-new",
        "(x25519-public",
        "(seal",
        "(open",
        "(scrypt-hash",
        "(scrypt-check",
    ] {
        assert!(help.contains(verb), "{verb} not in (help)");
    }
}

#[test]
fn sealing_and_password_checks_need_no_keys() {
    let root = workdir("seal-no-keys");
    let config = root.join("config.toml");
    std::fs::write(&config, "").unwrap();
    let daemon = Daemon::start(&root, &config);
    let eval = daemon.session();
    let bob = "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f";
    assert!(eval(&format!("(seal \"{bob}\" \"m\")")).starts_with("(ok "));
    let p256dh =
        "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4";
    let got = eval(&format!(
        "(webpush-encrypt \"{p256dh}\" \"BTBZMqHH6r4Tts7J_aSIgg\" \"m\")"
    ));
    assert!(got.starts_with("(ok "), "{got}");
    assert!(eval("(match (scrypt-hash \"pw\") ((ok v) v))").starts_with("scrypt$"));
    for form in [
        "(p256-key-new \"a\")",
        "(p256-public \"a\")",
        "(vapid-header \"a\" \"b\" \"c\")",
        "(x25519-key-new \"a\")",
        "(x25519-public \"a\")",
        "(open \"a\" \"m\")",
    ] {
        let got = eval(form);
        assert!(got.contains("no key directory configured"), "{form}: {got}");
    }
}

/// `bytes` as a Wisp string literal, one `\xHH` escape per byte: the reader
/// gives each as one raw byte.
fn wisp_bytes(bytes: &[u8]) -> String {
    let escaped: String = bytes.iter().map(|byte| format!("\\x{byte:02x}")).collect();
    format!("\"{escaped}\"")
}

/// The RFC 4226 section 5.3 dynamic truncation of an HMAC-SHA1, to 8 digits.
fn totp_code(mac_hex: &str) -> String {
    let mac: Vec<u8> = (0..40)
        .step_by(2)
        .map(|at| u8::from_str_radix(&mac_hex[at..at + 2], 16).unwrap())
        .collect();
    let offset = (mac[19] & 0x0f) as usize;
    let word = u32::from_be_bytes(mac[offset..offset + 4].try_into().unwrap()) & 0x7fff_ffff;
    format!("{:08}", word % 100_000_000)
}

#[test]
fn hmac_and_random_bytes_need_no_keys() {
    let root = workdir("hmac-random");
    let config = root.join("config.toml");
    std::fs::write(&config, "").unwrap();
    let daemon = Daemon::start(&root, &config);
    let eval = daemon.session();
    let hmac = |verb: &str, key: &[u8], data: &[u8]| {
        eval(&format!(
            "({verb} {} {})",
            wisp_bytes(key),
            wisp_bytes(data)
        ))
    };

    // RFC 2202 section 3, HMAC-SHA1 test cases 1-7.
    let aa80 = [0xaa; 80];
    let key4: Vec<u8> = (1..=25).collect();
    for (key, data, want) in [
        (
            &[0x0b; 20][..],
            &b"Hi There"[..],
            "b617318655057264e28bc0b6fb378c8ef146be00",
        ),
        (
            b"Jefe",
            b"what do ya want for nothing?",
            "effcdf6ae5eb2fa2d27416d5f184df9c259a7c79",
        ),
        (
            &[0xaa; 20],
            &[0xdd; 50],
            "125d7342b9ac11cd91a39af48aa17b4f63f175d3",
        ),
        (
            &key4,
            &[0xcd; 50],
            "4c9007f4026250c6bc8414f9bf50c86c2d7235da",
        ),
        (
            &[0x0c; 20],
            b"Test With Truncation",
            "4c1a03424b55e07fe7f27be1d58bb9324a9a5a04",
        ),
        (
            &aa80,
            b"Test Using Larger Than Block-Size Key - Hash Key First",
            "aa4ae5e15272d00e95705637ce8a3b55ed402112",
        ),
        (
            &aa80,
            b"Test Using Larger Than Block-Size Key and Larger Than One Block-Size Data",
            "e8e99d0f45237d786d6bbaa7965c7808bbff1a91",
        ),
    ] {
        assert_eq!(hmac("hmac-sha1", key, data), want, "{data:?}");
    }
    // Strings and bytes alike.
    assert_eq!(
        eval(
            "(hmac-sha1 (string->bytes \"Jefe\") (string->bytes \"what do ya want for nothing?\"))"
        ),
        "effcdf6ae5eb2fa2d27416d5f184df9c259a7c79"
    );

    // RFC 6238 appendix B, the SHA-1 column: the 8-digit TOTP at each time, from
    // hmac-sha1 over the count of 30-second steps.
    let seed = b"12345678901234567890";
    for (time, want) in [
        (59u64, "94287082"),
        (1111111109, "07081804"),
        (1111111111, "14050471"),
        (1234567890, "89005924"),
        (2000000000, "69279037"),
        (20000000000, "65353130"),
    ] {
        let mac = hmac("hmac-sha1", seed, &(time / 30).to_be_bytes());
        assert_eq!(totp_code(&mac), want, "at {time}");
    }

    // RFC 4231 test cases 1 and 2, HMAC-SHA256.
    assert_eq!(
        hmac("hmac-sha256", &[0x0b; 20], b"Hi There"),
        "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
    );
    assert_eq!(
        hmac("hmac-sha256", b"Jefe", b"what do ya want for nothing?"),
        "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
    );

    // random-bytes: the count asked for, 1 to 1024, fresh each call.
    for n in [1, 16, 1024] {
        assert_eq!(
            eval(&format!("(list-len (match (random-bytes {n}) ((ok v) v)))")),
            n.to_string()
        );
    }
    eval("(define one (match (random-bytes 32) ((ok v) v)))");
    eval("(define two (match (random-bytes 32) ((ok v) v)))");
    let (one, two) = (printed_bytes(&eval("one")), printed_bytes(&eval("two")));
    assert_eq!(one.len(), 32);
    assert_ne!(one, two, "two calls gave the same bytes");
    for (n, shown) in [("0", "0"), ("1025", "1025"), ("-1", "-1")] {
        assert_eq!(
            eval(&format!("(random-bytes {n})")),
            format!("(err (list u8) string \"random-bytes takes 1 to 1024 bytes, not {shown}\")")
        );
    }

    // Arguments of the wrong kind fail before reaching the host.
    for (form, want) in [
        ("(random-bytes \"8\")", "random-bytes expects"),
        ("(random-bytes)", "random-bytes expects"),
        ("(hmac-sha1 \"k\")", "hmac-sha1 expects"),
        ("(hmac-sha1 1 \"d\")", "hmac-sha1 expects"),
        ("(hmac-sha256 \"k\" 2)", "hmac-sha256 expects"),
    ] {
        let out = daemon.cli(&["eval", "crypto", form]);
        assert!(text(&out.stderr).contains(want), "{form}: {out:?}");
    }
    let help = eval("(help)");
    for verb in ["(random-bytes", "(hmac-sha1", "(hmac-sha256"] {
        assert!(help.contains(verb), "{verb} not in (help)");
    }
}

/// Every key keeps its identity across the move to theater:simple/keys (0305, tova): key
/// files in the formats the daemon has always written, each from a published key, give the
/// published public key, and ed25519 the published signature. `<name>.key` an ed25519
/// seed as hex (RFC 8032 7.1 test 1), `<name>.p256` a PKCS#8 PEM (RFC 8291's application
/// server key), `<name>.x25519` an X25519 secret as hex (RFC 7748 6.1, Alice).
#[test]
fn existing_key_files_keep_their_public_keys() {
    use p256::pkcs8::{EncodePrivateKey, LineEnding};
    let work = workdir("identity");
    let keys = work.join("keys");
    std::fs::create_dir_all(&keys).unwrap();
    std::fs::set_permissions(&keys, std::fs::Permissions::from_mode(0o700)).unwrap();
    let write = |name: &str, text: &str| {
        std::fs::write(keys.join(name), text).unwrap();
        std::fs::set_permissions(keys.join(name), std::fs::Permissions::from_mode(0o600)).unwrap();
    };
    write("ed.key", SEED);
    let scalar = base64::Engine::decode(
        &base64::engine::general_purpose::URL_SAFE_NO_PAD,
        "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw",
    )
    .unwrap();
    let pem = p256::SecretKey::from_slice(&scalar)
        .unwrap()
        .to_pkcs8_pem(LineEnding::LF)
        .unwrap();
    write("push.p256", &pem);
    write(
        "box.x25519",
        "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a",
    );
    let config = work.join("config.toml");
    std::fs::write(&config, format!("[keys]\ndir = \"{}\"\n", keys.display())).unwrap();
    let daemon = Daemon::start(&work, &config);
    let eval = daemon.session();

    assert_eq!(
        eval("(key-public \"ed\")"),
        format!("(ok string string \"{PUBLIC}\")")
    );
    assert_eq!(
        eval("(sign \"ed\" \"\")"),
        format!("(ok string string \"{SIGNATURE}\")")
    );
    assert_eq!(
        eval("(p256-public \"push\")"),
        "(ok string string \"BP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A8\")"
    );
    assert_eq!(
        eval("(x25519-public \"box\")"),
        "(ok string string \"8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a\")"
    );
}

/// (totp-check name code) through theater:simple/keys (#282): the code for the secret in
/// `<name>.totp` (base32, RFC 6238's SHA-1 seed "12345678901234567890"), computed here
/// independently, answers the step it matched; a wrong code, a missing secret and a bad
/// call don't.
#[test]
fn totp_check_answers_the_step_of_a_right_code() {
    use hmac::{Hmac, Mac};
    let work = workdir("totp");
    let keys = work.join("keys");
    std::fs::create_dir_all(&keys).unwrap();
    std::fs::set_permissions(&keys, std::fs::Permissions::from_mode(0o700)).unwrap();
    std::fs::write(keys.join("site.totp"), "GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ").unwrap();
    std::fs::set_permissions(
        keys.join("site.totp"),
        std::fs::Permissions::from_mode(0o600),
    )
    .unwrap();
    let config = work.join("config.toml");
    std::fs::write(&config, format!("[keys]\ndir = \"{}\"\n", keys.display())).unwrap();
    let daemon = Daemon::start(&work, &config);
    let eval = daemon.session();

    let code_at = |step: u64| {
        let mut mac = Hmac::<sha1::Sha1>::new_from_slice(b"12345678901234567890").unwrap();
        mac.update(&step.to_be_bytes());
        let mac = mac.finalize().into_bytes();
        let at = (mac[19] & 15) as usize;
        let n = u32::from_be_bytes([mac[at] & 0x7f, mac[at + 1], mac[at + 2], mac[at + 3]]);
        format!("{:06}", n % 1_000_000)
    };
    let step = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_secs()
        / 30;
    let answer = eval(&format!("(totp-check \"site\" \"{}\")", code_at(step)));
    // the step it matched: this one, or one either side if a step boundary passed
    let matched = (step - 1..=step + 1)
        .map(|s| format!("(ok u64 string {s}u64)"))
        .any(|want| want == answer);
    assert!(matched, "{answer} (step {step})");
    let far = code_at(step + 10);
    if (step - 1..=step + 1).all(|s| code_at(s) != far) {
        assert_eq!(
            eval(&format!("(totp-check \"site\" \"{far}\")")),
            "(err u64 string \"wrong code\")"
        );
    }
    assert!(eval("(totp-check \"none\" \"123456\")").starts_with("(err u64 string"));
    let out = daemon.cli(&["eval", "crypto", "(totp-check \"site\")"]);
    assert!(text(&out.stderr).contains("totp-check expects"), "{out:?}");
}
