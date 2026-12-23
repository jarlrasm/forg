# Crypto

> Status: works on .NET and on Node (`wasi.node.forg`), with the same results. Not on wasmtime or in the browser yet.

Hashes, HMAC, random bytes, signature checks and password hashes. The host does the work: SHA-256 and RSA in pure
forg would be far too slow, and forg has no bitwise operations. Everything the host does is an effect, so a
browser version can later use SubtleCrypto, which only has promises.

```
import Crypto;

main world::World =
  Crypto.sha256 (Bytes.fromString "abc") (r -> match r [
    Ok digest -> Console.print (Crypto.hex digest);
    Err e -> Console.printError e
  ]) world;
```

## API

```
Key       = type | RsaKey Bytes Bytes | EcKey String Bytes Bytes;
Algorithm = type | RS256 | ES256;

randomBytes   :: Int -> Eff<Result<Bytes, String>>;
sha256        :: Bytes -> Eff<Result<Bytes, String>>;
hmacSha256    :: Bytes -> Bytes -> Eff<Result<Bytes, String>>;
verify        :: Algorithm -> Key -> Bytes -> Bytes -> Eff<Bool>;
pbkdf2        :: Bytes -> Bytes -> Int -> Int -> Eff<Result<Bytes, String>>;
hashPassword  :: String -> Eff<Result<String, String>>;
checkPassword :: String -> String -> Eff<Bool>;
```

`Eff<a>` stands for `(a -> World -> World) -> World -> World`.

- `hmacSha256 key data`, `pbkdf2 password salt iterations length` (PBKDF2 with HMAC-SHA256, `length` in bytes).
- `verify algorithm key data signature` checks an RS256 (RSASSA-PKCS1-v1_5 with SHA-256) or ES256 (ECDSA P-256 with
  SHA-256) signature, as in JWS (RFC 7515). `RsaKey n e` and `EcKey crv x y` hold the fields of a JWK, decoded from
  base64url. An ES256 signature is the 64 bytes `r || s`. A wrong key type, a broken key or another curve than
  `P-256` gives `False`, not an error.
- `hashPassword` makes a 16-byte random salt and gives a PHC string,
  `$pbkdf2-sha256$i=600000$<salt>$<hash>` (base64 without padding). `hashPasswordWith iterations` chooses the
  number of iterations. `checkPassword password stored` reads the string, so a stored hash keeps working after the
  default changes. A string it cannot read gives `False`.
- Pure forg: `base64`, `fromBase64`, `base64Url` (no padding), `fromBase64Url` (padding optional), `hex` and
  `fromHex` (lowercase, case-insensitive when reading), and `constantTimeEquals`, which looks at every byte.

## Hosts

| | .NET (`dotnet.forg`) | Node (`wasi.node.forg`) |
|---|---|---|
| random bytes | `RandomNumberGenerator.GetBytes` | `crypto.randomBytes` |
| SHA-256, HMAC | `SHA256.HashData`, `HMACSHA256.HashData` | `crypto.createHash`, `crypto.createHmac` |
| RS256, ES256 | `Signatures` in `Forg.Runtime` (`RSA`, `ECDsa`) | `crypto.verify` with the key as a JWK |
| PBKDF2 | `Rfc2898DeriveBytes.Pbkdf2` | `crypto.subtle.deriveBits`, which does not block the event loop |

The .NET checks go through a small helper in `Forg.Runtime`, because `RSAParameters` and `ECParameters` are structs
that forg cannot fill through interop.

Left out of the first version: signing (OIDC only checks signatures), Argon2 and scrypt (not in .NET's standard
library), and other curves and hashes.

## Tests

The pure functions have compile-time tests in `module.forg`. `tests/interop/crypto.forg` (`ForgcInterop`) runs the
host functions on .NET and on Node against the same expected output: SHA-256 of "abc", HMAC from RFC 4231 case 2,
PBKDF2 from RFC 7914 §11, an RS256 and an ES256 signature made with Node for the test, changed data and signatures,
the wrong key type, a broken key, and a password hash round trip.
