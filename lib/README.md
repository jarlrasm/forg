# Biblioteker (`lib/`)

> Status: `Parsec`, `Json`, `HttpJson` og `Http` på .NET virker. `Http` på Node mangler. Se
> [SPEC §9.6](../docs/SPEC.md#96-biblioteker-og-mål) og avvikene i SPEC §14.

`lib/` inneholder forg-biblioteker som ikke hører til kjernen. Kjernen er de innebygde funksjonene: `Console`,
`File`, `String`, `List` og så videre. Bibliotekene er skrevet i forg, oppå `import dotnet`, JS-import og WIT
(§9.2). De importeres som andre filer (§4.1b), og kompilatoren finner dem via biblioteksmappene (`-I lib`,
`FORG_PATH`):

```
import Parsec;        # lib/Parsec.forg
import Http;          # lib/Http/module.forg + målfilen
import Http.Auth;     # lib/Http/Auth/module.forg, modulen heter Auth
```

## Mål og verter

| Mål | Vert |
|---|---|
| `dotnet` | .NET-exe |
| `wasi` (alias `wasm`) | WASI command på wasmtime eller Node (`--host wasmtime\|node`) |
| `browser` | wasm i en nettside |

## Enkle biblioteker og biblioteker med målfiler

Et bibliotek som er likt på alle mål, er én fil: `lib/Parsec.forg`.

Et bibliotek som trenger noe fra verten, er en mappe:

```
lib/
  Http/
    README.md          # design og bruk
    module.forg        # felles for alle mål: typer, signatur, rene funksjoner
    dotnet.forg        # implementasjon for dotnet
    wasi.node.forg     # implementasjon for wasi, bare når verten er Node
    tests.forg         # tester som kjøres mot hvert mål og hver vert biblioteket støtter
```

- **`import Http`** leser `Http.forg`, eller `Http/module.forg` hvis `Http` er en mappe.
- **Målfiler heter `<mål>.forg` eller `<mål>.<vert>.forg`.** `wasi.forg` gjelder alle wasi-verter, og
  `wasi.node.forg` gjelder bare Node. Den mest spesifikke filen vinner.
- **API-et er signaturen `<Modul>Sig` i `module.forg`** (`HttpSig`). `module.forg` og målfilen blir én modul.
- **Målene kommer fra filene.** Et bibliotek støtter de målene og vertene det har en fil for. Det finnes ingen
  manifestfil som kan komme ut av synk med koden. En mappe uten målfiler støtter alle mål.
- **Samme API på alle mål.** `module.forg` erklærer signaturen. Hver målfil gir en modul som oppfyller den, og
  typesjekkeren kontrollerer det.
- **Verten må være kjent når programmet bygges**, hvis programmet bruker en vertsspesifikk fil:
  `forg build --target wasi --host node`.
- **Avhengigheter.** Et bibliotek støtter snittet av sine egne mål og målene til bibliotekene det importerer.
  Kompilatoren regner dette ut.
- **Feil mål** gir samme feil som for innebygde funksjoner:

  ```
  -- NOT ON THIS TARGET ------------------------------------------- src/Main.forg

  The library `Http` has no implementation for wasi on wasmtime.

   1│ import Http;
      ^^^^^^^^^^^^
  It supports: dotnet, and wasi on node.
  ```

- **Nødutganger.** En målfil kan ha en ekstra undermodul (som `Http.Dotnet`) med ting bare den verten har. Bruker
  et program den, låses det til det målet.
- **Undermoduler** ligger i egne mapper (`lib/Http/Auth/`) og følger samme konvensjon. Modulnavnet er det siste
  leddet (`Auth`), som i §4.1b.

## Bibliotekene

| Bibliotek | dotnet | wasi (wasmtime) | wasi (node) | browser | Status |
|---|---|---|---|---|---|
| `Parsec` | ✓ | ✓ | ✓ | ✓ | virker |
| [`Http`](Http/README.md) | ✓ ASP.NET Core | – | (`node:http`) | – | virker på .NET, Node er design |
| [`Json`](Json/README.md) | ✓ | ✓ | ✓ | ✓ | virker (ren forg) |
| `HttpJson` | ✓ | – | (✓) | – | virker (snittet av Http og Json) |

Tabellen skal etter hvert genereres av kompilatoren fra filene og avhengighetene.
