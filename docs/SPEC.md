# Forg – språkdesign

> Status: utkast. Dokumentet beskriver språket slik det er bestemt, ikke hva kompilatoren kan i dag.
> Se «Implementasjonsstatus» nederst.

Forg er et lazy, rent funksjonelt språk der alle sideeffekter beskrives som en graf som bygges opp i en
verdi av typen `World`. Når et entrypoint returnerer en `World`, kjøres grafen med så mye parallellisme
som avhengighetene tillater. Språket har to backender, .NET og WebAssembly, og målene `dotnet`, `wasi` og
`browser` (§9.1).

## Innhold
1. [Grunnprinsipper](#1-grunnprinsipper)
2. [Syntaks](#2-syntaks)
3. [Typer](#3-typer)
4. [Moduler, signaturer og implicits](#4-moduler-signaturer-og-implicits)
5. [World og effekter](#5-world-og-effekter)
6. [Feil](#6-feil)
7. [Tilstand i programmer som kjører lenge](#7-tilstand-i-programmer-som-kjører-lenge)
8. [Compile time: partiell evaluering og tester](#8-compile-time-partiell-evaluering-og-tester)
9. [Interop med .NET, wasm og DOM](#9-interop-med-net-wasm-og-dom)
10. [Runtime](#10-runtime)
11. [Feilmeldinger](#11-feilmeldinger)
12. [Verktøy](#12-verktøy)
13. [Prosjekter og pakker](#13-prosjekter-og-pakker)
14. [Utsatt og åpne spørsmål](#14-utsatt-og-åpne-spørsmål)
15. [Implementasjonsstatus](#15-implementasjonsstatus)

---

## 1. Grunnprinsipper

- **Lazy.** Alt evalueres lazy. Strictness er kompilatorens ansvar (strictness-analyse og partiell evaluering),
  og har ingen syntaks.
- **Rent.** Funksjoner har ingen sideeffekter. Det eneste som «gjør noe», er en `World` som returneres fra et
  entrypoint.
- **Partiell evaluering ved kompilering.** Alt som ikke avhenger av World eller runtime-input, forsøkes evaluert
  av kompilatoren. Evalueringen har et budsjett, i steg eller tid. Kommer kompilatoren ikke i mål, blir uttrykket
  vanlig runtime-kode, og kompilatoren gir en advarsel.
- **Parallellisme fra avhengigheter.** Effekter kjører parallelt med mindre data eller en eksplisitt barriere (`!`)
  sier noe annet.
- **Gode feilmeldinger.** Kompilatorens feilmeldinger er en del av språket. Elm er forbildet.
- **Self-hosting.** Bootstrap-kompilatoren er skrevet i F#, men forg skal etter hvert kompilere seg selv.

---

## 2. Syntaks

### 2.1 Deklarasjoner
Hver deklarasjon binder et navn til **ett uttrykk**. Lokale hjelpere står i en `where`-blokk.
Blokker skrives i eksplisitte `[ ]`, og elementer skilles med `;`. Innrykk og linjeskift betyr ingenting.

```
area w::Float h::Float = w * h;

greeting name::String =
  "{salute}, {name}!"
  where [
    salute = "Hei"
  ];
```

En egen typesignatur kan stå foran deklarasjonen:

```
area :: Float -> Float -> Float;
area w h = w * h;
```

`let … in` brukes for bindinger midt i et uttrykk, for eksempel inne i en lambda:

```
File.readText "a.txt" (r -> let n = String.length r in Console.print "{n} tegn") world
```

### 2.2 Kall, currying og lambdaer
- Kall skrives med juxtaposisjon: `f x y`.
- Alle parametre curryes. `f x` er en funksjon som venter på `y`.
- Lambdaer: `x -> e`, `x y -> e` og `x::String -> e`.

```
add a::Int b::Int = a + b;
inc = add 1;
twice f x = f (f x);
four = twice inc 2;
```

### 2.3 Kommentarer
```
# en kommentar går ut linjen
```

### 2.4 Betingelser og mønstermatching
```
sign n::Int =
  match n [
    0 -> "null";
    x -> if x > 0 then "pluss" else "minus"
  ];

describe xs::List<Int> =
  match xs [
    []             -> "tom";
    [x]            -> "én: {x}";
    [x, ...rest]   -> "starter med {x}, og {List.length rest} til"
  ];
```

Mønstre kan være:
- literaler
- variabler og `_`
- konstruktører: `Circle r`, `Just x`
- records: `{ name, age }` og `{ name = n }`
- lister: `[]`, `[a, b]` og `[x, ...rest]`

`match` må dekke alle tilfeller. Kompilatoren lister opp mønstrene som mangler.

### 2.5 Strenger og interpolasjon
Strenger er UTF-8. `{uttrykk}` inne i en streng interpoleres via `Show`:

```
"Port {cfg.port}, {List.length users} brukere"
```

`\{` gir en bokstavelig `{`.

### 2.6 Operatorer
Settet er fast. Brukere kan ikke definere egne operatorer, men operatorene overlastes via implicit-moduler (se §4).

| Operator | Betydning | Via |
|---|---|---|
| `+ - * / %` | aritmetikk | `Num<a>` |
| `== !=` | likhet | `Eq<a>` |
| `< <= > >=` | ordning | `Ord<a>` |
| `&& \|\|` | logikk (lazy) | – |
| `++` | konkatenering | `Append<a>` |
| `\|>` | pipeline: `x \|> f` = `f x` | – |
| `>>` | komposisjon: `f >> g` = `x -> g (f x)` | – |
| `&` | slå sammen World-verdier eller effekter | – |
| `!` | barriere (postfix og infiks, se §5.4) | – |

`::` er typeannotasjon. Det finnes derfor ingen cons-operator; listemønsteret `[x, ...rest]` og `List.cons` brukes i stedet.

### 2.7 Generics og typeargumenter
Typeparametre skrives med vinkelparenteser: `Maybe<a>`, `List<Maybe<Int>>` og `Map<String, Int>`.

Typeargumenter i uttrykk gis på én av to måter:

```
port   = (parse "8080" :: Int);          # annotasjon: virker alltid
port   = parse::<Int> "8080";            # turbofish: typeargument direkte på funksjonen
person = Json.deserialize::<Person> text;
```

`::<` er entydig, så `a < b` fungerer alltid som sammenligning.

---

## 3. Typer

Typesystemet er Hindley-Milner med inferens. Annotasjoner er valgfrie, unntatt ved førsteklasses modulgrenser (§4).

### 3.1 Records
```
Person = type name::String, age::Int;

ola   = { name = "Ola", age = 40 } :: Person;
older p::Person = { p | age = p.age + 1 };
navn  = ola.name;
```

### 3.2 Sumtyper
Konstruktører har stor forbokstav. Feltene kan være navngitte eller posisjonelle.

```
Shape    = type | Circle radius::Float | Rect w::Float h::Float;
Maybe<a> = type | Just a | Nothing;
Result<a, e> = type | Ok a | Err e;

area s::Shape =
  match s [
    Circle r -> 3.14159 * r * r;
    Rect w h -> w * h
  ];
```

### 3.3 Innebygde typer
- **Heltall:** `Int` er vilkårlig stor, med en rask vei for små tall. `Int32` og `Int64` finnes for interop og ytelse.
  Aritmetikken gir nøyaktig samme svar ved kompilering, på .NET og på wasm.
- **Andre:** `Float`, `Bool` og `String` (UTF-8 på begge mål, konvertert ved .NET-grensen).
- **Samlinger:** `List<a>` er lazy og kan være uendelig; den er hovedverktøyet for strømmer. `Vector<a>`, `Map<k, v>`
  og `Set<a>` er persistente og brukes for data (se «Forberedelse til self-hosting: samlinger» i §15).

### 3.4 Totale funksjoner
Standardbiblioteket har ingen funksjoner som kan krasje:

```
List.head :: List<a> -> Maybe<a>;
(/)       :: Int -> Int -> Result<Int, DivideByZero>;
```

Ikke-terminering er fortsatt mulig.

---

## 4. Moduler, signaturer og implicits

### 4.1 Moduler
En modul er en førsteklasses verdi. Den kan inneholde verdier og typer, og den kan sendes rundt.

```
Shapes = module where [
  Shape = type | Circle radius::Float | Rect w::Float h::Float;
  area s::Shape = …;
  private helper x = …          # ikke synlig utenfor modulen
];
```

Alt er offentlig med mindre det merkes `private`.

### 4.1b Programmer over flere filer
Hver fil inneholder én modul. `import` leser en annen fil relativt til filen som importerer:

```
import Shapes;                                  # Shapes.forg
import Compiler.Lexer;                          # Compiler/Lexer.forg, modulen heter Lexer
import Geometry.Vector exposing [ Vector; add ];
```

- **Kvalifiserte navn:** Toppnivånavnene brukes med modulnavnet foran: `Shapes.area`, `Shapes.Shape` og
  `Shapes.Circle r`, også i mønstre.
- **`exposing`:** Navnene som står der, kan i tillegg brukes uten modulnavn. En type tar med seg konstruktørene sine.
- **Navn på filer og moduler:** Modulen i filen må hete det samme som filen. To filer i samme program kan ikke ha
  moduler med samme navn.
- **`private`:** Navn merket `private` kan bare brukes i sin egen modul.
- **Hele programmet kompileres samlet.** Compile-time-tester i importerte moduler kjøres også.
- **Ingen sykler:** Moduler kan ikke importere hverandre i en sirkel.
- **Mapper:** Er `Http` en mappe, leser `import Http` filen `Http/module.forg` og målfilen for målet det bygges
  for (§9.6).

### 4.2 Signaturer og abstrakte typer
En signatur (modultype) beskriver hva en modul har. Typer i en signatur kan være abstrakte.

```
Set<a> = sig where [
  T :: type;
  empty  :: T;
  add    :: a -> T -> T;
  member :: a -> T -> Bool
];
```

En funktor er en funksjon fra modul til modul:

```
MakeSet {O::Ord<a>} = module where [
  T = Tree<a>;             # skjult: utenfor modulen er T abstrakt
  empty = Leaf;
  add x s = …;
  member x s = …
] :: Set<a>;

IntSet = MakeSet::<Int>;
s = IntSet.add 3 IntSet.empty;   # s :: IntSet.T
```

Signaturer må annoteres der moduler brukes som verdier, som i OCaml. Kjernen er fortsatt HM.
Når argumentet til en funktor er kjent ved kompilering, anvender den partielle evaluatoren funktoren der,
og de abstrakte typene blir konkrete i den genererte koden.

### 4.3 Traits er signaturer, og implementasjoner er implicit-moduler
Det finnes ingen egen trait-mekanisme. En trait er en signatur, og en implementasjon er en modul:

```
Show<a> = sig where [ show :: a -> String ];

implicit ShowPerson = module where [
  show p = "{p.name} ({p.age})"
] :: Show<Person>;

describe {S::Show<a>} x::a = "Dette er {S.show x}";   # {…} er en implisitt parameter

describe ola                       # ShowPerson fylles inn av kompilatoren
sort {OrdByName} people            # eksplisitt overstyring
```

- Det kan finnes flere implementasjoner for samme type. Bare de som er merket `implicit` og er i skop, brukes
  automatisk, og en tvetydighet er en kompileringsfeil.
- Den partielle evaluatoren fjerner implisitte parametre der det er mulig.
- Modellen er «modular implicits», som i OCaml-forslaget og Scalas `given`/`using`.

---

## 5. World og effekter

### 5.1 World
`World` er en immutabel verdi som beskriver en **graf av effekter**. Funksjoner som returnerer World, tar også
World inn, og World er alltid **siste parameter**. Den skrives eksplisitt i signaturer og kall.

```
main :: World -> World;
main world = Console.print "Hello world!" world;
```

Når entrypointet returnerer World, kjører runtime grafen.

### 5.2 To former for effekter
```
Effect  = World -> World;                          # gjør noe
Eff<a>  = (a -> World -> World) -> World -> World;   # gjør noe og gir en a til en fortsettelse

Console.print    :: String -> World -> World;
Console.readLine :: (String -> World -> World) -> World -> World;
File.readText    :: Path -> (Result<String, IoError> -> World -> World) -> World -> World;
File.writeText   :: Path -> String -> World -> World;
```

Effekter returnerer **bare** World. En verdi fra en effekt kommer inn i en fortsettelse. Fordi World er sist og
alt curryes, kan fortsettelsen ofte skrives uten å nevne World:

```
greet world::World =
  Console.readLine (name -> Console.print "Hei {name}") world;
```

### 5.3 Fortsettelser kalles med en gang
Fortsettelsen kalles **mens grafen bygges**, ikke når effekten er ferdig. Verdien den får, er et lazy løfte.
Grafbyggingen stopper bare der kontrollflyten tvinger verdien, for eksempel i `match`, `if` eller `?`.
Nøsting viser derfor skop, ikke rekkefølge:

```
copyBoth world::World =
  File.readText "a.txt" (a ->
  File.readText "b.txt" (b ->
  try File.writeText "ab.txt" (a? ++ b?)
  catch (e -> Console.print "Feil: {e}"))) world;
```

(`try`/`?` er beskrevet i §6.3. Den tvinger `a` og `b`, men først inne i den innerste fortsettelsen, etter at
begge lesingene allerede ligger i grafen.)

Grafen:

```
readText a.txt ─┐
readText b.txt ─┴─► writeText ab.txt
```

Begge lesingene starter samtidig. Skrivingen venter på begge fordi den bruker begge verdiene.

Der kontrollflyten avhenger av et resultat, blir grafen **dynamisk** og utvides mens programmet kjører:

```
echoAll world::World =
  Console.readLine (line ->
    if line == "" then (w -> w) else Console.print line ! echoAll) world;
```

### 5.4 Rekkefølge og barrierer
- Rekkefølge bestemmes **bare** av dataavhengigheter og `!`.
- To effekter uten avhengighet kan kjøre i hvilken som helst rekkefølge, også om de bruker samme ressurs
  (to `Console.print`). Unntaket er muterbare fremmede objekter (§9.3).
- `!` er en **full barriere**: Alt som er lagt på World til og med den markerte effekten, må være ferdig før
  effekter på avledede World-verdier starter.

`!` finnes i tre former:

```
(Console.print "a" world)!                    # postfix på en World
(Console.print "a")!                          # postfix på en effekt: en effekt med barriere etter seg
Console.print "a" ! Console.print "b"         # infiks: «a ferdig, så b» (en effekt)
```

### 5.5 Forgreining og `&`
Samme World kan sendes til flere effekter. Grenene slås sammen med `&`, som virker både på World-verdier
og på effekter:

```
main world::World =
  Console.print "a" world & Log.write "b" world;

both = Console.print "a" & Log.write "b";    # en effekt
```

### 5.6 Alle effekter kjøres
En effekt som er lagt på World, kjøres alltid, også når resultatet ikke brukes.

### 5.7 Egne effekter som gir verdier
```
askName :: (String -> World -> World) -> World -> World;
askName k world =
  Console.readLine (raw -> k (String.trim raw)) (Console.print "Navn?" world)!;

main world::World =
  askName (name -> Console.print "Hei {name}") world;
```

---

## 6. Feil

### 6.1 Effekter gir `Result`
Effekter som kan feile, gir fortsettelsen en `Result`:

```
printFile path::Path world::World =
  File.readText path (r ->
    match r [
      Ok text -> Console.print text;
      Err e   -> Console.print "Feil: {e}"
    ]) world;
```

### 6.2 Bibliotek: `either`, `andThen`, `mapErr`
```
either  :: (e -> c) -> (a -> c) -> Result<a, e> -> c;
andThen :: (a -> Result<b, e>) -> Result<a, e> -> Result<b, e>;
mapErr  :: (e -> f) -> Result<a, e> -> Result<a, f>;
```

### 6.3 Sukker: `try … catch` med `?`
`x?` pakker ut en `Ok`. Hvis verdien er en `Err`, blir hele `try`-uttrykket i stedet `catch`-grenen:

```
main world::World =
  File.readText "config.json" (r ->
    try start (parseConfig r?)?
    catch (e -> Console.print "Feil: {e}")) world;
```

- `try … catch` er et vanlig uttrykk og virker også i ren kode. Det oversettes til `either` og `andThen`.
- Alle feiltyper i samme `try` må oppfylle et felles krav (`Show<e>`), og `catch` får en verdi med bare det.
- `try` må tvinge alle `?`-verdiene sine for å velge gren. Grafen blir dynamisk på det punktet.

---

## 7. Tilstand i programmer som kjører lenge

### 7.1 Hendelser er lazy lister
Hovedmodellen er at hendelser kommer som en uendelig lazy liste som foldes. Når koden matcher på listen, venter
den på neste hendelse:

```
main world::World = Console.lines (lines -> echo 1 lines) world;

echo n::Int lines::List<String> =
  match lines [
    []              -> (w -> w);
    [line, ...rest] -> Console.print "{n}: {line}" ! echo (n + 1) rest
  ];
```

Flere kilder kan flettes med `List.merge`.

### 7.2 Referanser for delt tilstand
For tilstand som deles mellom parallelle håndterere finnes `Ref`, med atomiske oppdateringer:

```
import Http;

main world::World =
  Ref.new 0 (counter ->
    Http.serve 8080 (req respond ->
      Ref.modify counter (n -> n + 1) (n ->
        respond (Http.text 200 "Besøk nr {n}")))) world;
```

### 7.3 HTTP-tjenester
HTTP ligger ikke i kjernen. Biblioteket [`lib/Http`](../lib/Http/README.md) (§9.6) er skrevet i forg og har samme
API på ASP.NET Core (`dotnet`) og Node (`wasi` på Node):

```
import Http;

handle req::Http.Request respond =
  match List.cons req.method req.path [
    ["GET"]              -> respond (Http.text 200 "Hei");
    ["GET", "users", id] -> respond (Http.text 200 "Bruker {id}");
    _                    -> respond Http.notFound
  ];

test "rot svarer" = (Http.simulate [] handle (Http.get "/")).status == 200;

main world::World = Http.serve 8080 handle world;
```

- En handler er en `Eff<Response>`: `Request -> (Response -> World -> World) -> World -> World`.
- Ruting er mønstermatching. Det finnes ingen ruting-DSL.
- Hver forespørsel er en egen World-gren, så forespørsler kjører parallelt.
- Middleware er `Handler -> Handler`. Verdier som innlogget bruker sendes videre som typede argumenter.
  Veikartet mot produksjon (auth, TLS, grenser, strømming, WebSockets …) står i bibliotekets README.

---

## 8. Compile time: partiell evaluering og tester

### 8.1 Partiell evaluering
Kompilatoren evaluerer alt den kan:
- rene uttrykk
- funktorer med kjente argumenter
- implicits
- den statiske delen av effektgrafen

```
banner = List.repeat 3 "ho" |> String.join " ";   # blir "ho ho ho" ved kompilering
```

Hvis grafen er helt statisk, kan schedulen beregnes ved kompilering. Evalueringen har et budsjett, og overskrides
det, blir koden runtime-kode med en advarsel.

### 8.2 Tester kjøres ved kompilering
```
test "teller besøk" =
  (record { total = 0, byPath = Map.empty } "/a").total == 1;

test "hilser med navn" =
  simulate ["Ola"] askAndGreet
    == [Print "Navn?", Barrier, ReadLine, Print "Hei Ola"];
```

- En test som feiler, er en kompileringsfeil. Er testen en sammenligning (`a == b`), viser feilmeldingen begge sidene.
- `simulate :: List<String> -> (World -> World) -> List<Event>` kjører en effekt mot en falsk World og returnerer
  effektene som `Event`-verdier: `Print`, `ReadLine`, `ReadFile`, `WriteFile`, `Sleep`, `Barrier`, `DotNet`,
  `PrintError`, `WriteBytes` (sti og antall bytes), `Exit` og `ListFiles`. I en simulering er `Process.args` en tom liste.
  - Listen er input til `Console.readLine`. Filsystemet er tomt og simuleres i minnet.
  - Effektene kjøres én om gangen, i den rekkefølgen de legges på World, så resultatet er deterministisk.
  - Det er mulig fordi World bare er en beskrivelse.
- `simulateValue :: List<String> -> ((a -> World -> World) -> World -> World) -> Maybe<a>` kjører en `Eff<a>` på
  samme måte og gir verdien som fortsettelsen ble kalt med første gang, eller `Nothing`. `Http.simulate` bygger på den.
- Det finnes ingen ekte World ved kompilering, bare simulerte. Derfor er det trygt for kompilatoren å evaluere
  hva som helst.

---

## 9. Interop med .NET, wasm og DOM

### 9.1 Standardbibliotek
Et felles standardbibliotek (`Console`, `File`, `Time`, `Random` …) med implementasjon per mål. Http er et
bibliotek skrevet i forg (§7.3, §9.6).
Målene er `dotnet`, `wasi` (WASI command) og `browser` (wasm i en nettside).

De innebygde funksjonene er delt i to tydelige grupper (`Prelude.core` og `Prelude.targetOnly`):

- **Kjernen finnes på alle mål:** alle rene funksjoner (`show`, `String.*`, `Int.*`, `Float.*`, `List.*`, `simulate`,
  `simulateValue`),
  `Ref.*`, `Time.sleep`, `Console.print` (`console.log` i nettleseren) og `Console.printError` (stderr,
  `console.error` i nettleseren). `Float.toBytes` gir de åtte bytene i et desimaltall, minst signifikante først. Et program som bare bruker kjernen,
  kjører overalt.
- **Noen mål:** Bruk av en av disse på et mål som mangler den, gir feilen `NOT ON THIS TARGET`.

| Innebygd | dotnet | wasi | browser |
|---|---|---|---|
| `Console.readLine`, `Console.lines` | ✓ | ✓ | – |
| `File.readText`, `File.readBytes`, `File.writeText`, `File.writeBytes`, `File.list` | ✓ | ✓ | – |
| `Process.args`, `Process.exit` | ✓ | ✓ | – |

En nettside har ikke stdin, filsystem, kommandolinje eller exit-kode og kan ikke lytte på en port.
`File.list mappe` gir navnene på filene i en mappe (ikke undermapper), i ingen bestemt rekkefølge.
`Process.args` gir argumentene uten programnavnet. `Process.exit` avslutter med en gang, så den bør komme etter
en `!`. Nettleser-spesifikke effekter
(`Dom.*`, `Html.*`, `fetch`) havner i den andre gruppen når de kommer.

`forg check --target <mål>` sjekker for et mål (standard er `dotnet`). `wasm` er det samme målet som `wasi`, og
`forg build/run --target wasm` sjekker mot det. Nettleseren har ingen backend ennå.

### 9.2 Import fra .NET og WIT
.NET-assemblies og wasm-komponenter (WIT) importeres automatisk fra metadata.

**Alt som importeres, går gjennom World, med mindre det erklæres `pure`:**

```
import dotnet "System" where [
  pure Math.Sqrt;
  pure Math.Max
];
import dotnet "System.Net.Http";      # alt herfra blir effekter

Math.Sqrt :: Float -> Float;          # ren: kan evalueres ved kompilering

HttpClient.GetStringAsync :: HttpClient -> String
  -> (Result<String, DotNetError> -> World -> World) -> World -> World;
```

- `pure` betyr rent **og deterministisk på tvers av maskiner**, fordi kallet kan kjøres ved kompilering.
  Kulturavhengige metoder (`ToUpper`, `ToString`) er derfor ikke rene.
- Kompilatoren har en innebygd liste over kjente rene metoder. `[Pure]`-attributtet i .NET kan foreslå renhet,
  men bestemmer den aldri alene.
- `Task<T>` blir et løfte i grafen.
- Unntak blir `Result<…, DotNetError>`, også for rene funksjoner som kan kaste.
- `null` blir `Maybe`.
- .NET-interfaces og WIT-interfaces blir signaturer. WIT-`resource` og .NET-klasser blir moduler med abstrakte typer.
- Forg-moduler kan eksporteres med `export`.
- JS-moduler importeres med `import js "node:http" as NodeHttp;` når verten er Node eller nettleseren. Et
  `Promise` blir et løfte, som `Task<T>`.
- I et prosjekt er `import dotnet`, `import js` og `import wit` bare lov i wrapper-prosjekter (§13.3).

**Callbacks** er speilbildet av at `Task<T>` blir et løfte. Der .NET eller JS venter en funksjon, sendes en
forg-effekt:

| .NET eller JS forventer | forg sender |
|---|---|
| `Func<A, Task>`, `RequestDelegate`, `(a) => Promise<void>` | `A -> World -> World` |
| `Func<A, Task<B>>`, `(a) => Promise<B>` | `A -> (B -> World -> World) -> World -> World` (en `Eff<B>`) |

Hvert kall fra verten lager en ny World-gren. `Task`/`Promise` fullføres når grenens effekter er ferdige, eller
med `B` når fortsettelsen kalles. Regelen er generell og gjør at biblioteker som `Http` kan skrives i forg.

- Regelen gjelder alle delegattyper som returnerer `Task` eller `Task<B>`, også egne som `RequestDelegate`.
- Feiler en effekt i grenen, eller kaster forg-koden mens grenen bygges, feiler `Task`-en.
- Kalles fortsettelsen aldri i en `Eff<B>`, feiler `Task<B>`-en når grenen er ferdig.

### 9.3 Muterbare fremmede objekter
Effekter på **samme** muterbare fremmede objekt (for eksempel en `StringBuilder`, en `HttpClient` eller en DOM-node)
kjøres én om gangen. Ulike objekter kjører fortsatt parallelt. Dette er et bevisst unntak fra §5.4,
fordi fremmede objekter ikke er trådsikre.

- Effekter som er klare samtidig (barrierene deres er ferdige), kjøres i den rekkefølgen de ble lagt på World.
- En effekt venter aldri på en effekt som ble lagt på World tidligere, men som ikke er klar ennå. Ellers kunne en
  effekt etter en `!` vente på en effekt som `!` selv venter på.

### 9.4 DOM og UI
Standardbiblioteket følger Elm-arkitekturen:

```
Msg   = type | Inc;
State = type clicks::Int;

view state::State =
  Html.div [] [
    Html.text "Klikk: {state.clicks}";
    Html.button [Html.onClick Inc] [Html.text "+"]
  ];

update msg::Msg state::State =
  match msg [ Inc -> { state | clicks = state.clicks + 1 } ];

main world::World =
  Dom.app "#root" (msgs -> Dom.render (List.scan update { clicks = 0 } msgs |> List.map view)) world;
```

- `view` og `update` er rene og kan testes ved kompilering.
- Hendelser er en lazy liste.
- `Dom.render` er effekten og kjører på hovedtråden.
- Direkte DOM-effekter (`Dom.query`, `Node.setAttribute` …) finnes for spesialtilfeller. De serialiseres som
  muterbare fremmede objekter.

### 9.5 Entrypoints
- `main :: World -> World` er entrypoint for kjørbare programmer, både som .NET-exe og som WASI command.
- `export` brukes for biblioteker og wasm-komponenter (§9.7).

### 9.6 Biblioteker og mål
Biblioteker utenfor kjernen ligger i [`lib/`](../lib/README.md), er skrevet i forg og importeres som andre filer
(§4.1b) via biblioteksmappene. Et bibliotek som er likt på alle mål, er én fil (`lib/Parsec.forg`). Et bibliotek
som trenger noe fra verten, er en mappe:

```
lib/Http/
  module.forg        # felles: typer, signatur, rene funksjoner
  dotnet.forg        # målfil for dotnet
  wasi.node.forg     # målfil for wasi, bare på Node
  tests.forg         # kjøres mot hvert mål og hver vert biblioteket støtter
```

- **Målfiler heter `<mål>.forg` eller `<mål>.<vert>.forg`.** Den mest spesifikke vinner. Bruker programmet en
  vertsspesifikk fil, må verten oppgis når det bygges (`forg build --target wasi --host node`).
- **Målene kommer fra filene.** Et bibliotek støtter de målene og vertene det har en fil for. En mappe uten
  målfiler støtter alle mål.
- **Samme API overalt:** Hver målfil sjekkes mot signaturen i `module.forg`.
  - Signaturen er den som heter `<Modul>Sig` (`HttpSig`). Hver av medlemmene må være definert, enten i `module.forg`
    eller i målfilen, ellers gir kompilatoren `MISSING MEMBERS` i målfilen.
  - `module.forg` og målfilen blir én modul. Målfilen ser alt i `module.forg` uten kvalifisering, og omvendt.
  - Medlemmene får typen fra signaturen som annotasjon, så en målfil med feil type gir `TYPE MISMATCH` der
    definisjonen står.
- **Avhengigheter:** Et bibliotek støtter snittet av sine egne mål og målene til bibliotekene det importerer.
- **Feil mål** gir `NOT ON THIS TARGET`, som for innebygde funksjoner, med en liste over målene biblioteket støtter.
  Feilen kommer på `import`-linjen i filen som bruker biblioteket, også når det er en avhengighet som mangler målet.
- **Uten `--host`** brukes bare `<mål>.forg`. En vertsspesifikk fil (`wasi.node.forg`) krever `--host`.
- **Nødutganger:** En målfil kan ha en ekstra undermodul (som `Http.Dotnet`) med ting bare den verten har. Bruker
  et program den, låses det til det målet.

### 9.7 Kalle forg fra C# og JavaScript
En modul merket `export` får et typet lag rundt seg, generert fra signaturen. Den som kaller, ser vanlige
C#-klasser eller JavaScript-funksjoner og merker ikke thunks, closures eller World.

```
Geometry = export module where [
  Point = type x::Float y::Float;
  Shape = type | Circle center::Point r::Float | Rect a::Point b::Point;

  area :: Shape -> Float;
  area s = match s [ Circle _ r -> 3.14159 * r * r; Rect a b -> (b.x - a.x) * (b.y - a.y) ];

  primes :: List<Int>;                                    # uendelig og lazy
  saveReport :: String -> Shape -> World -> World;        # effekt
  loadShape :: String -> (Result<Shape, String> -> World -> World) -> World -> World
] :: GeometryApi;
```

- Bare medlemmene i signaturen eksporteres.
- Alle typer på grensen må kunne avbildes. Hvis ikke, gir kompilatoren feilen `UNEXPORTABLE TYPE`.
- Polymorfe medlemmer kan ikke eksporteres. De må gis en konkret type i signaturen.

**Typeavbildning på grensen:**

| forg | C# | JavaScript/TypeScript |
|---|---|---|
| `Int` | `BigInteger` (`long` for `Int64`) | `bigint` |
| `Float`, `Bool`, `String` | `double`, `bool`, `string` | `number`, `boolean`, `string` |
| record (`Point`) | `sealed record Point(double X, double Y)` | `{ x: number, y: number }` |
| sumtype (`Shape`) | `abstract record Shape` med `Shape.Circle` og `Shape.Rect` | `{ tag: "Circle", center, r } \| { tag: "Rect", a, b }` |
| `Maybe<a>` | `T?` | `T \| undefined` |
| `Result<a, e>` | gir `a`, kaster `ForgException<E>` ved `Err` (og `TryX` som gir `Result<T, E>`) | gir `a`, kaster ved `Err` |
| `List<a>` | `IEnumerable<T>`, lazy | `Iterable<T>` (generator), lazy |
| `a -> b` | `Func<A, B>` | `(a: A) => B` |
| `World -> World` | `Task` | `Promise<void>` |
| `Eff<a>` (fortsettelse) | `Task<T>` | `Promise<T>` |
| abstrakt type | ugjennomsiktig klasse | ugjennomsiktig objekt |

- **Argumenter** evalueres før de sendes inn.
- **Resultater** evalueres helt før de gis tilbake, unntatt `List`, som tvinges element for element når den
  som kaller, itererer.
- **Curryede funksjoner** blir metoder og funksjoner med flere parametere.
- **Effekter:** Et kall bygger en ny World, kjører grafen med scheduleren og gir et `Task` eller `Promise` som er
  ferdig når alle nodene er ferdige.

**Fra C#:** `forg build --lib` gir en `.dll` som refererer `Forg.Runtime`. Hver eksportert modul blir en statisk
klasse i navnerommet `Forg.Exports`:

```csharp
using Forg.Exports;

var s = new Shape.Circle(new Point(0, 0), 2.0);
double a = Geometry.Area(s);

foreach (var p in Geometry.Primes.Take(10)) Console.WriteLine(p);

await Geometry.SaveReport("report.txt", s);           // kjører World-grafen parallelt
Shape loaded = await Geometry.LoadShape("s.json");    // Err gir ForgException<string>
```

**Fra JavaScript:** `forg build --target node|browser --lib` gir `Geometry.wasm`, `Geometry.mjs` og
`Geometry.d.ts`. Wasm-modulen eksporterer rå `anyref`-funksjoner og små hjelpere (strenger, data, tvinging), og
`.mjs`-filen gjør konverteringen:

```js
import { Geometry } from "./Geometry.mjs";
const g = await Geometry.load();

g.area({ tag: "Circle", center: { x: 0, y: 0 }, r: 2 });   // 12.566…
for (const p of g.primes()) { if (p > 50n) break; console.log(p); }
await g.saveReport("report.txt", shape);
const shape = await g.loadShape("s.json");                  // avvises ved Err
```

- Uten JSPI kjøres effektene synkront, og løftet er ferdig med en gang.
- Senere blir den samme signaturen en WIT-world (`forg build --wit`). Da kan modulen brukes fra wasmtime, Rust
  eller via `jco` uten egen `.mjs`-lim.

---

## 10. Runtime

- **Graf:** En World peker til en «frontier» av noder. En effekt blir en node med avhengigheter. `!` lager en
  barrierenode, og `&` slår sammen frontier-settene.
- **Scheduler:** Starter en node så snart avhengighetene er ferdige. Programmet avslutter når alle noder og alle
  utsatte grafutvidelser er ferdige.
- **.NET:** Kjører på trådpoolen.
- **Wasm:** Async først (asynkrone WASI- og JS-kall via JSPI og WASI 0.3), og wasm threads for CPU-parallellisme
  når hosten støtter det.
- **Lazy verdier:** Thunks er memoiserte og trådsikre.

---

## 11. Feilmeldinger

Elm er forbildet. Hver feilmelding har:
- en kategori i versaler (`TYPE MISMATCH`, `UNKNOWN NAME`, `MISSING PATTERNS`, `PARSE ERROR` …)
- fil og posisjon
- et kildeutdrag med linjenumre og understreking
- en forklaring i hele setninger, skrevet som kompilatorens egen stemme
- et konkret hint, og et «did you mean»-forslag der det passer

Eksempel:

```
-- TYPE MISMATCH ------------------------------------------------ src/Main.forg

The 2nd argument to `add` is not what I expect:

 7│   total = add 1 "2";
                    ^^^
This argument is a string of type:

    String

But `add` needs the 2nd argument to be:

    Int

Hint: Use `parse::<Int>` to turn a String into an Int. It gives a Result, since
the text might not be a number.
```

Kompilatoren:
- husker *hvorfor* to typer må være like (hvilket argument, hvilken gren, hvilken annotasjon), og viser bare
  delene av typene som er forskjellige
- har egne meldinger for forg-spesifikke feil: World som ikke sendes videre, `!` på noe som ikke er World,
  og en fortsettelse som ikke returnerer World
- rapporterer flere uavhengige feil, men aldri følgefeil
- skriver meldingene på engelsk

Feilmeldingene har egne golden-tester (`tests/errors/`) og endres bare bevisst.

---

## 12. Verktøy
Prioritert tidlig:
- **LSP:** typer ved hover og feilmeldinger i editoren.
- **Visualisering av effektgrafen:** både statisk og under kjøring, med parallellitet og barrierer.
- **REPL:** med simulert World.
- **Formatter.**

---

## 13. Prosjekter og pakker

> Design. Ingenting i dette kapitlet er implementert ennå.

### 13.1 Prosjektfil
Et prosjekt beskrives i `Project.forg`. Det er en vanlig forg-modul som kompilatoren evaluerer ved kompilering:

```
Project = module where [
  name    = "jarl/webshop";
  version = "0.3.0";
  kind    = App;                      # App, Library eller Wrapper
  targets = [DotNet, Wasi];
  main    = "src/Main.forg";
  deps = [
    git  "github.com/jarl/forg-json" "v1.2.0",
    path "../forg-util",
    git  "github.com/jarl/forg-npgsql" "v9.0.1"
  ];
]
```

- Prosjektfilen får ingen World, så den kan ikke gjøre I/O. Den er typesjekket, og feil i den gir vanlige
  feilmeldinger.
- `targets` bruker de samme målene som kompilatoren.
- Uten prosjektfil virker `forg build fil.forg` som før.

### 13.2 Import av pakker
Hver avhengighet blir en biblioteksmappe (§15, «Biblioteksmapper»), som `-I`. Modulene i den importeres som andre
filer (§4.1b):

```
import Json exposing [ Value ];       # Json.forg eller Json/ i jarl/forg-json
import Npgsql;                        # forg-API-et fra wrapperen jarl/forg-npgsql
```

- Hvor pakken kommer fra, og hvilken versjon, står bare i prosjektfilen. Kildekoden endres ikke ved oppgradering.
- Finnes samme modulnavn i to avhengigheter, er det en feil (`AMBIGUOUS MODULE`). Feilmeldingen nevner begge
  pakkene.
- Mål avgjøres som for biblioteker med målfiler (§9.6): en pakke støtter snittet av sine egne mål og målene til
  pakkene den bruker.

### 13.3 Wrapper-prosjekter
Eksterne avhengigheter (NuGet-pakker, npm-pakker, wasm-komponenter) og `import dotnet`, `import js` og `import wit`
er bare lov i et wrapper-prosjekt:

```
Project = module where [
  name    = "jarl/forg-npgsql";
  kind    = Wrapper;
  native  = [ nuget "Npgsql" "9.0.1" ];
  targets = [DotNet];
]
```

- Wrapperen gir et forg-API med signaturer. Brukerne ser ikke .NET-, JS- eller WIT-typene direkte.
- `native`, `import dotnet`, `import js` og `import wit` utenfor en wrapper er en kompileringsfeil med hint om
  `forg new --wrapper`.
- Hvilke mål en wrapper støtter, følger av målfilene og `native`.
- Bibliotekene i `lib/` følger med kompilatoren og regnes som pålitelige. De kan bruke vertsimport i målfilene sine.

### 13.4 Signering
En avhengighet må være signert hvis den rører World eller er en wrapper. Rene pakker trenger ingen signatur.

- **Kompilatoren avgjør om en pakke er effektfull:** Den er det hvis en offentlig verdi har `World` i typen, hvis
  den bruker en innebygd effekt, eller hvis den er en wrapper. Dette regnes ut på nytt hos brukeren, så pakken kan
  ikke lyve om det.
- `forg publish` signerer manifestet (hash av kilden, hash av den offentlige modulsignaturen, om pakken er
  effektfull, og `native`) med en ed25519-nøkkel.
- Godkjente nøkler står i prosjektfilen eller i brukerens `trust.forg`. `forg add` viser nøkkelen til en effektfull
  pakke og ber om godkjenning, og nøkkelen lagres i `forg.lock`.
- Signaturen sjekkes ved nedlasting og ved hver bygging. Mangler den, er den feil, eller har pakken byttet nøkkel,
  er det en kompileringsfeil til brukeren godkjenner.
- En ren pakke som blir effektfull i en ny versjon, krever signatur og ny godkjenning.
- Eget prosjekt og `path`-avhengigheter signeres ikke.

### 13.5 Signert utgivelsesliste
Hver pakke har en signert liste over alle utgivelsene sine (`releases.forg`). Hver rad har versjon, hash av
kildetreet, hash av den offentlige modulsignaturen, om pakken er effektfull, `native` og nøkkel-ID. Utgiveren
signerer hele listen hver gang den endres.

- **Ingen bytte av innhold:** En versjon kan ikke få nytt innhold, selv om git-taggen flyttes.
- **Ingen nedgradering:** Klienten husker forrige liste og avviser en eldre liste eller en liste der versjoner
  mangler.
- **Tilbaketrekking:** En versjon kan merkes `yanked` eller `compromised` med en grunn, og `forg build` advarer.
- **Nytt nøkkelpar:** Den gamle nøkkelen signerer et innslag om at den nye tar over. Da kan nøkkelbyttet sjekkes, og
  brukeren trenger ikke godkjenne nøkkelen på nytt.
- **Endringer synes før nedlasting:** `forg update` ser av listen om en ny versjon endrer API-et eller blir
  effektfull.
- Senere, sammen med et register: en felles logg der man bare kan legge til (som Go sin sumdb), slik at ingen kan vise
  ulike lister til ulike brukere.

### 13.6 Versjoner
- Versjonen bestemmes av den offentlige signaturen, som i Elm: fjernet eller endret medlem gir ny major, nytt medlem
  gir ny minor, ellers patch. `forg diff` viser endringene. Å bli effektfull er en major-endring.

### 13.7 Låsefil og cache
- `forg.lock` har kilde, nøyaktig versjon eller commit, sha256 av kildetreet, hash av signaturen og signeringsnøkkel
  for hver avhengighet.
- Kilder lagres i en cache adressert på innhold. Kompilerte moduler og resultatene av compile-time-tester caches med
  hash av kilde, kompilatorversjon og mål.
- `forg build --offline` bygger bare fra cachen. `forg vendor` kopierer avhengighetene inn i prosjektet.

### 13.8 Kilder
- `git` (tag eller commit), `path` og `url` med påkrevd sha256.
- `nuget`, `npm` og wasm-komponenter bare som `native` i wrappere.
- Et sentralt register er utsatt.

### 13.9 Kommandoer
```
forg new <navn> [--wrapper]       lag et nytt prosjekt
forg add <kilde>@<versjon>        legg til en avhengighet og oppdater forg.lock
forg fetch | update | vendor
forg build | run | check          uten filargument: hele prosjektet
forg diff | publish               signaturbasert versjonering og signering
forg why <pakke>                  hvorfor pakken er med, og om den er effektfull
```

---

## 14. Utsatt og åpne spørsmål
- **Pakker:** sentralt register, felles logg over utgivelser og avgrenset World (`World<Console>`). Resten av
  designet står i §13.
- **Vertsimport i vanlige prosjekter:** om `import dotnet "System"` også skal kreve en wrapper.
- **Strictness-analyse:** detaljene er utsatt.
- **Nøyaktig semantikk for `&`** når grener forgreines fra ulike World-forfedre.
- **Representasjon av dynamiske modulverdier** i runtime.
- **Feilgjenoppretting i parseren:** tas når LSP-en lages.
- **Biblioteker:** versjonering følger pakkene (§13.6).
- **`Http`:** om `wasi:http` (WASI 0.3) skal gi Http på wasmtime. Se [lib/Http](../lib/Http/README.md).

---

## 15. Implementasjonsstatus

Bootstrap-kompilatoren er skrevet i F# (.NET 10) med FParsec.

```
src/Forg.Diagnostics   feilmeldinger i Elm-stil
src/Forg.Syntax        AST og FParsec-parser
src/Forg.Types         HM-typesjekker, exhaustiveness, prelude
src/Forg.Core          kjerne-IR og nedsenking fra AST
src/Forg.Backend.Cil   CIL via PersistedAssemblyBuilder
src/Forg.Runtime       (C#) thunks, closures, World-graf, scheduler, innebygde funksjoner
src/forg               CLI: forg check | build | run [--dump-graph]
tests/                 golden-tester: programs/*.forg (+ .out/.in) og errors/*.forg (+ .txt)
```

Testene kjøres med `dotnet test`. Golden-filene oppdateres med `FORG_UPDATE_GOLDEN=1 dotnet test`.

### Milepæl 1: hva som virker
- Records, sumtyper, generics, `match` med exhaustiveness-sjekk, `if`, `let`/`where`, lambdaer, currying og
  strenginterpolasjon.
- HM-inferens med signaturer og let-polymorfi.
- World med `!` (postfix og infiks), `&`, fortsettelser som kalles med en gang med lazy løfter, og en parallell
  scheduler på trådpoolen.
- Innebygde funksjoner: `Console.print`, `Console.readLine`, `File.readText`, `File.writeText` og `Time.sleep`,
  pluss et lite utvalg fra `String`, `List`, `Int` og `Float` (se `src/Forg.Types/Prelude.fs`).
- Elm-aktige feilmeldinger for parsefeil, typefeil, ukjente navn og felt (med forslag), manglende mønstre,
  World-feil, for mange argumenter, `=` brukt i stedet for `==` og manglende `;`.

### Midlertidige avvik fra designet
- **Operatorer (løst i 3b):** Operatorene brukte innebygde typebegrensninger i stedet for implicit-moduler.
- **Strenger:** De bruker .NETs UTF-16-strenger internt. `String.length` teller kodepunkter.
- **Feiltyper:** `/` og `%` gir `Result<a, String>`, og `File.readText` gir `Result<String, String>`.
  Egne feiltyper kommer senere.
- **EOF:** `Console.readLine` gir `""` ved slutten av input, ikke `Maybe`.
- **Uferdige konstruksjoner:** Moduler som verdier, signaturer, `implicit`, `try`/`?`, `test`, `import`, `export`,
  `private`-sjekk og turbofish er ikke implementert ennå.
- **Halekall (løst):** Kompilatoren lager nå halekall; se «Forberedelse til self-hosting: halekall og strictness».

### Milepæl 2: hva som virker
- **Partiell evaluering:** Toppnivåverdier som ikke er funksjoner, regnes ut ved kompilering og bakes inn som
  konstanter. Lukkede deluttrykk inne i funksjoner (uten frie variabler) foldes også.
  - **Budsjetter:** 2 000 000 steg per toppnivåverdi og 100 000 per deluttrykk. Rekursjonsdybden er begrenset
    til 100 000.
  - **Når kompilatoren gir opp:** Verdier som er for store (over 2 000 elementer) eller uendelige, beholdes
    som lazy runtime-kode. En advarsel gis bare når en toppnivåverdi ikke blir ferdig, eller når den krasjer.
- **Compile-time-tester:** `test "navn" = …` kjøres med et budsjett på 50 000 000 steg, og `simulate` er på plass.
- **Implementasjon:** Evaluatoren tolker kjerne-IR-en med runtime-bibliotekets egne verdier, så resultatet ved
  kompilering og ved kjøring er likt per konstruksjon (`src/Forg.Core/PartialEval.fs`).
- **Ikke gjort ennå:** inlining av konstanter på tvers av definisjoner, spesialisering av funksjoner for kjente
  argumenter og planlegging av statiske effektgrafer ved kompilering.

### Milepæl 3a: hva som virker
- **`try … catch (e -> …)` med `x?`:** Alle `?` i en `try` sjekkes før resten kjører, og kan derfor bare bruke navn
  fra utenfor `try`. Kompilatoren gir en egen feilmelding ellers.
- **Signaturer:** `S<a> = sig where [ … ]`.
- **Moduler:** `module where [ … ] :: S<T>` er verdier. Signaturen bestemmer hvilke medlemmer som synes, og
  `M.medlem` leser dem.
- **Implicits:** `implicit`-moduler og implisitte parametre `{D::S<a>}` fylles inn av kompilatoren og kan
  overstyres med `f {Modul} …`. Implisitte parametre sendes videre til andre funksjoner som trenger dem.
- **Feilmeldinger:** for manglende og feil medlemmer, ukjente medlemmer, manglende og tvetydige implicits,
  moduler uten signatur og `?` utenfor eller for dypt inne i en `try`.

### Avvik i milepæl 3a
- **Implisitte parametre må deklareres:** De utledes ikke. Kode som bruker en implicit for en generisk type, må
  selv ha en `{D::S<a>}`-parameter, ellers gir kompilatoren en feil.
- **Samme feiltype i `try`:** Alle `?` i en `try` må ha samme feiltype. Det felles kravet `Show<e>` fra §6.3 er ikke
  implementert.

### Milepæl 3b: hva som virker
- **Implicit-moduler med egne implisitte parametre:** For eksempel
  `implicit DescribeList {D::Describe<a>} = module where [ … ] :: Describe<List<a>>`. Kompilatoren bygger
  `DescribeList(DescribeInt)` selv, også i flere nivåer.
- **Abstrakte typer:** `T :: type` i signaturer, `T = type …` inne i moduler og typealiaser på toppnivå.
  - **Forsegling:** Navngitte moduler forsegles, så `IntSet.T` er ugjennomsiktig utenfor `IntSet`.
  - **`S.T` i parametertyper:** `{S::Set<a>}` gjør `S.T` tilgjengelig i senere parametertyper.
- **Funktorer:** funksjoner fra modul til modul, som `MakeSet {C::Compare<a>} = module where [ … ] :: Set<a>`.
  `IntSet = MakeSet :: Set<Int>` finner `Compare<Int>` selv, og `MakeSet {Backwards}` gir den eksplisitt.
- **Operatorer på egne typer:** `+ - *` og unær minus bruker `Num<a>`, `< <= > >=` bruker `Ord<a>` og `++` bruker
  `Append<a>`. Signaturene og modulene for de innebygde typene (`NumInt`, `OrdString`, `AppendList` …) står i en
  prelude skrevet i forg (`src/Forg.Types/Prelude.fs`).
  - **Rask vei:** For innebygde typer brukes de innebygde operasjonene direkte.
  - **Generisk kode:** Kode med `{N::Num<a>}` bruker modulen.

### Avvik etter milepæl 3b
- **`==` og `!=` er strukturelle** for alle typer, også egne typer, uten noen `Eq`-modul.
- **`/` og `%` virker bare på `Int` og `Float`.**
- **Implisitte parametre utledes ikke.** Generisk kode som bruker operatorer uten `{N::Num<a>}`, virker bare
  med innebygde typer. Kompilatoren forklarer dette i feilmeldingen.
- **Funktorresultater er gjennomsiktige** til de bindes til et navn (`IntSet = …`). Først da forsegles de.
  Forseglingen virker bare når den abstrakte typen ikke er generisk.
- **Tester kan ikke ha `where`.**

### Milepæl 4: hva som virker
- **`import dotnet "Namespace" where [ … ]`:** importerer de oppførte medlemmene. Typene utledes fra metadata.
  - **Hva som kan importeres:** statiske og instansmetoder, konstruktører (`Type.new`), felt og properties.
  - **Typeavbildning:**

    | .NET | forg |
    |---|---|
    | heltall | `Int` |
    | `double` og `float` | `Float` |
    | `string` | `String` |
    | `bool` | `Bool` |
    | arrays og `IEnumerable<T>` | `List` |
    | resultater som kan være `null` (fra nullability-metadata) | `Maybe` |
    | `Task<T>` | venter på resultatet |
    | andre klasser og structs | ugjennomsiktige typer (`StringBuilder`) |
  - **Overloads:** Er det flere, velges én med en annotasjon (`Math.Max :: Int -> Int -> Int`). De bredeste
    talltypene foretrekkes.
  - **`pure`:** Medlemmer merket `pure` er vanlige funksjoner og kan kjøres ved kompilering. Med `Result<T, String>`
    som resultattype blir unntak til `Err`.
  - **Effekter:** Andre medlemmer er effekter. Effekter med resultat gir fortsettelsen en `Result<T, String>`.
- **Serialisering per objekt:** Effekter på samme muterbare objekt (en .NET-instans eller en `Ref`)
  kjøres én om gangen, i den rekkefølgen de ble lagt på World (§9.3).
- **`Ref`:** `Ref.new`, `Ref.read`, `Ref.write` og `Ref.modify`. `modify` er atomisk og gir den nye verdien.
- **Hendelser som lazy lister:**
  - `Console.lines` gir input-linjene. Hver linje leses først når listen tvinges så langt.
  - (De innebygde `Http.serve`, `Http.method`, `Http.path`, `Http.body` og `Http.respond` er erstattet av `lib/Http`.)
- **I simuleringer:** .NET-effekter blir `DotNet`-hendelser med `Err` som resultat.

### Avvik i milepæl 4
- **Bare oppførte medlemmer:** Bare medlemmene som står i `where [ … ]`, importeres, ikke hele navnerom.
- **Interfaces:** De blir ugjennomsiktige typer, ikke signaturer.
- **Ikke implementert ennå:** WIT-import og `export`. Det kommer med wasm-backenden.
- **Feiltype:** Feil fra .NET er `String`, ikke en egen `DotNetError`-type.
- **Unntak i rene kall:** Et unntak i et `pure`-kall uten `Result`-annotasjon er en kjørefeil.
- **Ytelse:** Hvert importert medlem får en kompilert delegat (expression trees) og ferdigvalgte konverteringer,
  så kall går ikke via `MethodInfo.Invoke`. Et kall koster likevel rundt 0,2 µs ekstra, fordi argumentene
  konverteres og pakkes inn i objekter. Direkte `call` i den genererte koden ville fjerne det meste av resten.

### Milepæl 5 (første del): wasm-backend
- **Kommandoer:**
  - `forg build fil.forg --target wasm` gir `Modul.wasm`, som er en WasmGC-modul for WASI preview 1, og `Modul.mjs`.
  - `forg run fil.forg --target wasm --host wasmtime|node` kjører den.
  - Den samme `.wasm`-filen kjører på wasmtime (`wasmtime run -W gc=y,function-references=y --dir . Modul.wasm`) og
    på Node 24 (`node Modul.mjs`, som bruker `node:wasi`).
- **Ingen eksterne verktøy:** Kompilatoren skriver wasm-binærformatet selv (`src/Forg.Backend.Wasm/Wasm.fs`).
- **Runtime-biblioteket** er skrevet som wasm-instruksjoner i en liten F#-DSL (`Runtime.fs`). Det inneholder thunks,
  closures, data, show, likhet, lazy lister, World og WASI-I/O.
- **Representasjon:** Samme som på .NET. Alt er `anyref`, thunks og closures er GC-structs, og strenger er UTF-8-arrays.
- **Effekter** kjøres én om gangen i den rekkefølgen de legges på World, slik `simulate` gjør, men for ekte. Det er en
  gyldig plan etter semantikken i §5, fordi barrierer og dataavhengigheter alltid respekteres.
- **Tester:** Alle golden-programmene, unntatt .NET-importen, gir identisk utskrift på .NET, wasmtime og Node.
  Testsuiten kjører dem på begge vertene.

- **Heltall med vilkårlig presisjon** (`Bignum.fs`): `Int` er i64 så lenge tallet får plass. Ved overflyt, og for
  store literaler, tar et bignum-bibliotek i wasm over. Hvert resultat gjøres så lite som mulig, så like tall alltid
  har samme representasjon.
  - Deling avkorter mot null, og resten har samme fortegn som dividenden, som i .NET.
- **Eksakt formatering av desimaltall:** korteste form som leses tilbake til samme verdi (Burger & Dybvig), med .NETs
  regler for vitenskapelig notasjon.
  - Fast notasjon brukes når eksponenten er mellom −4 og 16, ellers formen `1E+17` eller `2.5E-05`.
  - Spesialverdiene skrives `Infinity`, `-Infinity`, `NaN` og `-0.0`.
- **`Int.toFloat` er korrekt avrundet på begge mål.** .NETs egen konvertering fra `BigInteger` til `double` avkorter, så
  .NET-runtime-en avrunder nå selv.
- Programmet `tests/programs/numbers.forg` sammenligner grensetilfellene på alle tre vertene.

### Avvik på wasm
- **Strenger:** `String.toUpper` og `String.toLower` endrer bare ASCII, og `String.trim` fjerner bare ASCII-mellomrom.
- **Ingen overlapp:** Effekter overlapper ikke ennå, heller ikke asynkron I/O.
- **Ikke tilgjengelig på wasm:** `import dotnet`, `simulate` og `simulateValue` når programmet kjører. Compile-time-tester
  med `simulate` virker, fordi de kjøres av kompilatoren. Kompilatoren peker på stedet i koden.
- **Ikke implementert ennå:** WIT-import, `export`, DOM og JSPI.

### Forberedelse til self-hosting: programmer over flere filer
- **Imports:** `import X;`, `import A.B.X;` og `exposing`, som beskrevet i §4.1b.
- **Omdøping som kjenner skop:** Hver importert moduls toppnivånavn får modulnavnet som prefiks, men lokale variabler
  med samme navn får være i fred (`src/Forg.Syntax/Modules.fs`).
- **Navn i utskrift:** `show` viser konstruktører og records uten modulnavn, som i kildekoden.
- **Feilmeldinger:** for manglende moduler (med forslag), feil modulnavn, import-sykler, private navn, ukjente navn i
  `exposing`, og navn som finnes i en importert modul men brukes ukvalifisert.
- **Rettet feil:** Typesjekkerens tellere var globale, så to kompileringer samtidig kunne ødelegge for hverandre.
  De er nå trådlokale.

### Forberedelse til self-hosting: strengbiblioteket
- **Strenger er sekvenser av Unicode-kodepunkter.** Lengder og indekser teller kodepunkter, likt på alle mål.
  `String.length` teller derfor kodepunkter også på .NET, der den før talte grafemer.
- **Nye funksjoner,** alle med dataene sist for `|>`:
  - `String.codePoints`, `String.fromCodePoints` og `String.chars`. Ugyldige kodepunkter blir U+FFFD.
  - `String.slice start end` begrenser indeksene til strengen.
  - `String.contains`, `String.startsWith`, `String.endsWith`, `String.indexOf` (gir `Maybe<Int>`),
    `String.replace` og `String.repeat`.
  - `String.toFloat` godtar `[+-]sifre[.sifre][e[+-]sifre]` og er korrekt avrundet. På wasm brukes eksakt
    bignum-aritmetikk; subnormale resultater kan der avvike med én enhet i siste plass.
  - `Char.isDigit`, `isAlpha`, `isAlphaNum`, `isSpace`, `isUpper` og `isLower` tar et kodepunkt og bruker
    ASCII-klasser, så svaret er likt på alle mål.
- **Strenglitteraler** har fått escapen `\u{hex}`.
- `tests/programs/strings.forg` sammenligner .NET, wasmtime og Node.

### Forberedelse til self-hosting: samlinger
- **Alltid tilgjengelig:** `Map<k, v>`, `Set<a>` og `Vector<a>` er moduler som alle programmer importerer, med typen
  eksponert: `Map<String, Int>`, `Map.insert`, `Set.member`, `Vector.get`. Navnene `Map`, `Set` og `Vector` er
  reservert for dem.
- **Skrevet i forg** (`Prelude.modules` i `src/Forg.Types/Prelude.fs`), som AVL-trær. Kart og mengder er ordnet etter
  `compare`, vektorer etter posisjon. Begge backendene kompilerer den samme koden, og konstruktørene er skjult for
  programmer.
- **Funksjoner:**
  - `Map`: `empty`, `singleton`, `insert`, `get` (gir `Maybe`), `member`, `remove`, `update`, `size`, `isEmpty`,
    `toList`, `fromList`, `keys`, `values`, `foldl`, `foldr`, `map`, `filter` og `union`.
    `toList`/`fromList` bruker recorden `Map.Entry` (`{ key, value }`).
  - `Set`: `empty`, `singleton`, `insert`, `remove`, `member`, `size`, `isEmpty`, `toList`, `fromList`, `union`,
    `intersect`, `diff`, `filter`, `map` og `foldl`.
  - `Vector`: `empty`, `length`, `get`, `set`, `push`, `fromList`, `toList`, `foldl`, `foldr`, `isEmpty` og `map`.
- **`compare :: a -> a -> Int`** er en ny innebygd funksjon. Den gir en total ordning på alle verdier unntatt
  funksjoner:
  - tall
  - strenger etter kodepunkt
  - `False` før `True`
  - data etter konstruktør og deretter felt for felt, så lister ordnes leksikografisk

  Svaret er likt på .NET og wasm.
- **Sammenligning og visning etter innhold:** `==`, `compare` og `show` ser på innholdet i en samling, ikke på formen
  på treet. Samlingene vises som `Map.fromList [...]`, `Set.fromList [...]` og `Vector.fromList [...]`.
- **Kostnad:** Modulene kompileres inn i hvert program, og det koster rundt 50 ms per kompilering.

### Forberedelse til self-hosting: halekall og strictness
- **Halekall på begge mål:** Kall i haleposisjon (kroppen til en funksjon, grenene i `if` og `match`, kroppen i
  `let`) bruker ikke stakken. På .NET blir det et `tail.`-kall rett til closurens kode, og på wasm `return_call_ref`.
  wasmtime kjøres med `-W tail-call=y`, og Node støtter det uten flagg.
- **Strictness-analyse** (`src/Forg.Core/Strictness.fs`): En parameter er strikt hvis funksjonskroppen alltid evaluerer
  den. Ved fullstendige kall regnes argumentene til strikte parametre ut før kallet, i stedet for å bli thunks.
  - Det gjelder funksjoner på toppnivå og lokale funksjoner (`where`, `let`).
  - Akkumulatorer som `sumTo (n - 1) (acc + n)` bygger derfor ikke lange kjeder av thunks.
  - Betydningen er den samme, fordi funksjonen uansett ville ha evaluert argumentet.
- **Test:** `tests/programs/loops.forg` kjører løkker med én million iterasjoner: direkte rekursjon, akkumulator, gjensidig
  rekursjon, `match` og lokale hjelpefunksjoner, og løkker over lazy lister. Den kjøres på .NET, wasmtime og Node.
  Ti millioner iterasjoner går også uten at stakken vokser.

### Parser-kombinatorer i forg (`lib/Parsec.forg`)
- **Et bibliotek i FParsec-stil, skrevet i forg.** Det skal brukes til å skrive kompilatoren i forg.
- **Input** er en `List<Int>` med kodepunkter. Å gå tilbake er da bare å ta vare på den gamle tilstanden.
- **Semantikk som i FParsec:**
  - `orElse` prøver neste alternativ bare når den første parseren feilet uten å konsumere input.
  - `attempt` gjør en feil etter konsumering om til en feil uten konsumering.
  - Feil fra samme posisjon slås sammen til «expected a, b or c». `label` tilsvarer `<?>`, og `quiet` fjerner
    forventningene fra en parser som lyktes.
- **Pipelines i stedet for egne operatorer:** `succeed f |> keep p |> skip q`. I tillegg finnes `map`, `map2`,
  `map3`, `andThen`, `next` (FParsecs `>>.`), `between`, `choice`, `optional`, `many`, `many1`, `skipMany`, `sepBy`,
  `sepBy1`, `sepEndBy`, `chainl1`, `lookahead`, `notFollowedBy`, `position`, `eof`, `satisfy`, `char`, `string`,
  `manySatisfy`, `many1Satisfy`, `spaces`, `spaces1`, `int` og `float`.
- **Rekursive grammatikker** kan referere til seg selv direkte, fordi definisjonene er lazy. Det trengs ingen
  `createParserForwardedToRef`.
- `Parsec.parse p text` gir `Result<a, Problem>`, og `Parsec.describe` gir teksten
  `line 3, column 7: expected a digit or `)``.
- **Eksempler og tester:** `tests/programs/calculator.forg` (presedens, parenteser, høyreassosiativ `^`) og
  `tests/programs/json.forg`. Begge kjøres på .NET, wasmtime og Node.

### Biblioteksmapper og andre endringer
- **Biblioteksmapper:** En import leses først relativt til filen som importerer, deretter fra hver biblioteksmappe gitt
  med `-I mappe` eller `FORG_PATH`. Testene bruker `lib`.
- **Annotert record-literal:** `({ ... } :: Pos)` velger record-typen når flere typer har de samme feltene.
- **Bedre feilmeldinger:**
  - et hint når et nøkkelord, som `then` eller `test`, brukes som navn
  - et hint om `\{` når en `{` i en streng blir lest som en interpolasjon
- **Rettet feil:** Typesjekkeren fant avhengigheter mellom definisjoner uten å ta hensyn til lokale navn.
  - **Hva som skjedde:** En lokal parameter `value` i `Map`-modulen ble regnet som en referanse til et program sitt
    toppnivå-`value`. Da ble `Map`-funksjonene monomorfe i det programmet.
  - **Nå:** Avhengighetsanalysen tar hensyn til parametre, `let`, `where`, mønstre og lambdaer.

### Self-hosting, steg 1: parseren i forg (`compiler/`)
- **Filer:**
  - `compiler/Ast.forg`: syntakstreet
  - `compiler/Parse.forg`: hele grammatikken, skrevet på `lib/Parsec.forg`
  - `compiler/Sexp.forg`: skriver treet som S-uttrykk
  - `compiler/Forgc.forg`: hovedprogrammet
- **Kjøring:** `forgc parse <fil> [-I mappe]` følger importene på samme måte som F#-kompilatoren og skriver ut hver
  modul sortert på filsti: `dotnet out/Forgc.dll parse compiler/Forgc.forg -I lib`.
- **Filer i tillegg:** `compiler/Util.forg` (lister, sortering, tekst) og `compiler/Diagnostics.forg` (posisjoner,
  diagnoser og Elm-aktig utskrift, likt `Forg.Diagnostics`).
- **Felles format:** `forg parse <fil> [-I mappe]` skriver samme format fra F#-parseren (`src/forg/Sexp.fs`).
  Hver node har posisjonen sin (`@linje:kolonne-linje:kolonne`), så testene sjekker posisjonene også.
- **Parsefeil:** `Parsec` har fått FParsec sin `<??>` (`context`), sluttposisjonen til siste token (`markEnd`,
  `lastEnd`) og navnet på inputen (`parseNamed`, `inputName`). `forgc` gir derfor samme parsefeil som F#-kompilatoren,
  med samme tekst og posisjon.
- **Tester (`SelfHostedParser`):**
  - `forgc` gir byte for byte samme tre som F#-parseren for alle filer i `tests/programs`, `tests/servers`,
    `compiler` og `lib`.
  - På wasmtime og Node gjelder det samme når `forgc` parser seg selv.
  - Parsefeilene i `tests/errors` blir de samme fra `forgc` som fra F#-kompilatoren.
- **Ytelsestester (`SelfHostedPerformance`):**
  - Testene kjøres uten parallellitet, og hver måling er den raskeste av tre kjøringer.
  - Den første testen sammenligner `forgc` som parser seg selv (`compiler/` og `lib/Parsec.forg`, 36 kB) med
    `forg parse` på de samme filene, begge som egne prosesser.
  - Grensen står i `Budget` i testene. Den var 12 ganger F#-tiden, men er hevet til 30 mens kompilatoren skrives
    ferdig. Posisjonene i syntakstreet gjorde parseren tregere, og den skal optimaliseres når kompilatoren er ferdig.
  - Den andre testen måler hvor lang tid F#-kompilatoren bruker på å kompilere `forgc`, fase for fase.
  - Kjør med `dotnet test --filter SelfHosted --logger "console;verbosity=detailed"` for å se tallene.
- **Tall ved innføring:**

  | Måling | Tid |
  |---|---|
  | `forgc` på .NET | 800 ms (110 ms oppstart) |
  | `forgc` på wasmtime | 510 ms |
  | `forgc` på Node | 370 ms (80 ms oppstart) |
  | `forg parse` (F#) som prosess | 150 ms |
  | `forg parse` (F#) i prosess, varm | 19 ms |
  | F#-kompilatoren kompilerer `forgc`, varm | 92 ms: parse 30, typesjekk 9, partiell evaluering og strictness 9, CIL 19, wasm 24 |

  Selve parsingen i forg er altså omtrent 35 ganger tregere enn FParsec når oppstarten trekkes fra.
- **Kompileringstid av seg selv:** Foreløpig kan `forgc` bare parse. Når typesjekker og backend er skrevet i forg,
  utvides ytelsestesten til å sammenligne hele kompileringen.
- **Modullasteren (`compiler/Modules.forg`):** Den leser importene, finner sykluser og manglende moduler, sjekker
  `exposing` og `private` og skriver om navnene til kvalifiserte navn, akkurat som `Forg.Modules`.
  - `forg resolve <fil>` og `forgc resolve <fil>` skriver hele programmet etter dette steget, eller feilene.
  - Testene sammenligner begge for alle programmer, alle feiltester og kompilatoren selv.
  - `compiler/Prelude.forg` genereres fra `Forg.Prelude` (innebygde funksjoner, typer, operatorer og kildekoden til
    `Map`, `Set` og `Vector`). En test sjekker at filen er oppdatert; `FORG_UPDATE_GOLDEN=1` skriver den på nytt.
- **Typesjekkeren (`compiler/Types.forg`, `compiler/Check.forg`, `compiler/Exhaustive.forg`):**
  - Den følger `Forg.Check` funksjon for funksjon: HM med nivåer, skranker (`Num`, `Ord`, `Eq`, `Append`,
    `WorldLike`), signaturer, abstrakte typer og forsegling, implisitte moduler, utsatte operatorer, `try`/`?`,
    uttømmende `match` og de samme Elm-aktige feilmeldingene.
  - F#-versjonen bruker muterbar union-find og unntak. I forg er det en tilstandsmonade (`Types.Step`): tilstanden
    har typevariablene (lenke, nivå og skranker), og feil går som verdier (`Failure`).
  - Tabellene som lowering trenger (felt, records, modulmedlemmer, implisitte argumenter) bruker nøkkelen
    `Ast.exprKey`, som er sorten til noden pluss posisjonen.
  - `forg types <fil>` og `forgc types <fil>` skriver typen til hvert globale navn, eller feilene. Testene sammenligner
    dem for alle programmer og feiltester som ikke importerer fra .NET.
  - **Gjenstår:** import fra .NET. Det skal komme via en leser for .NET-metadata skrevet i forg, slik at det også
    virker når `forgc` kjører på wasm.
- **Lowering og strictness (`compiler/Core.forg`, `compiler/Strictness.forg`):** De lager samme Core-program som
  `Forg.Core` og `Forg.Strictness`, også med de samme variabelnumrene. `forg core <fil> [--strict]` og
  `forgc core <fil> [--strict]` skriver programmet (`src/forg/CoreText.fs`, `compiler/CoreText.forg`), og testene
  sammenligner dem for alle programmer og for kompilatoren selv.
- **Wasm-backenden (`compiler/Wasm.forg`, `WasmLib.forg`, `WasmRuntime.forg`, `WasmCodegen.forg`):**
  - `forgc build <fil> --target wasm [-o mappe]` gir de samme bytene som `forg build --target wasm --no-eval`.
    `--no-eval` slår av partiell evaluering i F#-kompilatoren, siden den ennå ikke finnes i `forgc`.
  - Runtimen i `WasmRuntime.forg` ble oversatt maskinelt fra `Runtime.fs` og `Bignum.fs`. Strenger og
    funksjonsreferanser registreres i samme rekkefølge som i F#, så indeksene blir de samme.
  - Mappen `-o` må finnes fra før.
- **Bootstrap på wasm:** `forgc`, kompilert av seg selv til wasm og kjørt på wasmtime, kompilerer seg selv til
  nøyaktig de samme bytene. Testen `Bootstrap` sjekker fikspunktet: stage 2 og stage 3 skal være like.
- **CIL-backenden (`compiler/Binary.forg`, `Cil.forg`, `Pe.forg`, `CilCodegen.forg`):**
  - `forgc build <fil> [-o mappe] [--runtime Forg.Runtime.dll]` lager en .NET-assembly uten Reflection.Emit.
    `Pe.forg` skriver PE-filen og ECMA-335-metadataene selv: tabeller, heaps (`#~`, `#Strings`, `#US`, `#GUID`,
    `#Blob`) og metodekropper.
  - Koden er den samme som fra `src/Forg.Backend.Cil/Cil.fs`: én statisk metode per lambda og per thunk,
    `Forg.Runtime` for verdier og primitiver, og `tail.`-kall i haleposisjon. Bytene er ikke de samme som fra F#.
  - Filen har én seksjon (`.text`) og ingen import-stub. `dotnet` trenger ikke stuben for en IL-only-assembly.
  - Assemblyen refererer til `System.Runtime`, `System.Runtime.Numerics` og `Forg.Runtime`. `forgc` kopierer
    `Forg.Runtime.dll` fra stien i `--runtime` (standard: `Forg.Runtime.dll` i arbeidsmappen) og skriver
    `<navn>.runtimeconfig.json`.
  - Tilstanden i kodegeneratoren oppdateres gjennom `match`, som tvinger den gamle verdien. Ellers holder hver nye
    thunk på hele den forrige tilstanden, og det å bygge `forgc` brukte 5 minutter og 6 GB i stedet for ett minutt.
- **Import fra .NET i `forgc` (`compiler/Metadata.forg`, `DotNet.forg`, `declareImports` i `Check.forg`):**
  - `forgc` leser .NET-metadata selv, fra dll-ene i den delte .NET-runtimen. Det virker derfor også når `forgc`
    kjører på wasm.
  - **Hvor:** `--dotnet <mappe>` peker på mappen med dll-ene (for eksempel
    `/usr/lib/dotnet/shared/Microsoft.NETCore.App/10.0.16`). Uten flagget prøver `forgc` `10.0.60` ned til `10.0.0`
    under de vanlige installasjonsmappene, siden `File.list` ikke viser mapper.
  - **Hvilke dll-er:** bare når programmet har `import dotnet`, og da i rekkefølgen F#-kompilatoren bruker:
    `System.Private.CoreLib`, navnerommet selv, `System.Runtime`, `System.Console`, `System.Collections`,
    `System.Net.Http` og `System.Text.Json`.
    - Mangler en importert type der, leser `forgc` alle dll-ene i `Microsoft.NETCore.App` og
      `Microsoft.AspNetCore.App` (samme versjon). Det tilsvarer indeksen over rammeverket i `DotNet.fs`.
    - Typer som er videresendt (`ExportedType`), følges til assemblyen der de er definert.
    - Filer som ikke er .NET-assemblies, hoppes over.
  - **Callbacks (§9.2):**
    - Et delegatparameter blir en forg-funksjon når delegaten gir `Task` eller `Task<T>`.
    - Typeargumentene til generiske delegater (`Func<HttpContext, Task>`) settes inn i `Invoke`.
    - Delegater som .NET gir tilbake, kan ikke brukes.
  - **Grensesnitt:** Medlemmene hentes fra grensesnittet og alle grensesnittene det arver, med typeargumentene satt
    inn (`IHeaderDictionary.Keys` fra `IDictionary<string, StringValues>`).
  - **Overloads og feilmeldinger:**
    - Et medlem med `::` kan snevres inn til en subtype av parameteren (`TextWriter.Write :: StringWriter -> …`).
    - Navn med `get_` og `set_` kan importeres.
    - `char` rangeres sist blant overloads.
    - Et medlem som finnes, men ikke kan brukes, får sin egen forklaring.
  - `runtimeconfig.json` tar med `Microsoft.AspNetCore.App` når programmet bruker typer derfra.
  - Semantikken er den samme som i `DotNet.fs`:
    - Arvede instansmedlemmer er med, og et medlem som overstyres, telles bare én gang.
    - Overloads sorteres stabilt etter den samme rangeringen, i metadata-rekkefølge.
    - `Maybe` kommer fra `NullableAttribute`, `NullableContextAttribute` og `MaybeNullAttribute`.
  - Runtimen binder medlemmet med en spec-streng som `Interop.cs` leser. Typene står der med enkle assemblynavn
    (`System.Math, System.Private.CoreLib`), som `Type.GetType` godtar.
  - `simulateValue` finnes nå også i evaluatoren i `forgc`, så testene i `lib/Http` kjøres ved kompilering.
  - **Ved kompilering** kan ikke `forgc` kalle .NET. En global som trenger det, regnes ut når programmet kjører. En
    test som trenger det, blir ikke kjørt, og `forgc` gir advarselen `TEST NOT RUN`.
  - Wasm-runtimen løser nå opp absolutte stier mot mappene som er forhåndsåpnet. Med `wasmtime --dir /usr/lib/dotnet`
    kan `forgc.wasm` dermed lese runtimen. Node-runneren åpner bare `.`.
- **Bootstrap på .NET:** `forgc` kompilert av F#-kompilatoren bygger `forgc` (stage 2), og stage 2 bygger stage 3.
  Stage 2 og stage 3 er like. Hvert steg tar rundt ett minutt.
- **Runtime:** Fortsettelser etter en effekt og selve effektene kjører nå på egne tråder med 256 MB stakk
  (`BigStack` i `Forg.Runtime`), som hovedtråden. Før kjørte de på trådpoolen med vanlig stakk, og lange late
  kjeder ga stack overflow.
- **`Bytes`:** en innebygd type for binærdata med oppslag i konstant tid. `Bytes.length :: Bytes -> Int`,
  `Bytes.get :: Int -> Bytes -> Int` (feil utenfor området), `Bytes.toList :: Bytes -> List<Int>` og
  `Bytes.fromList :: List<Int> -> Bytes` (tar hvert tall modulo 256). `show` gir `Bytes.fromList [1, 2]`.
  - På .NET er verdien klassen `Bytes` i `Forg.Runtime`. På wasm og i evaluatoren ved kompilering er den en
    konstruktør med navnet `<bytes>`, som ikke kan skrives i forg, rundt en byte-array eller en liste.
  - En `Bytes`-verdi blir ikke til en konstant ved kompilering. Den regnes ut når programmet kjører.
- **`File.readBytes`:** `String -> (Result<Bytes, String> -> World -> World) -> World -> World`, på `dotnet` og
  `wasi`. `forgc` bruker den til å kopiere runtimen og til å lese .NET-metadata.
- **F#-backenden for wasm** har ikke `Bytes` eller `File.readBytes`. Den bygger derfor ikke lenger `forgc`;
  testene bygger `forgc.wasm` med `forgc`.
- **Evaluering ved kompilering (`compiler/Eval.forg`, `compiler/PartialEval.forg`):**
  - En lat tolk for Core, bygget som en abstrakt maskin (CEK) der fortsettelsen er en liste av rammer. Rekursjon i
    programmet bruker derfor ikke stakken til `forgc`.
  - Thunks ligger i en heap med tilstandene `Pending`, `Delayed`, `Ready` og `Busy`. En `Busy`-thunk som blir
    tvunget igjen, gir «This value depends on itself». Avbrytes evalueringen, går thunken tilbake til `Pending`, slik
    som i runtimen.
  - Hvert funksjonskall legger en ramme på fortsettelsen, også i haleposisjon. Grensen er 100 000 kall, og budsjettene
    er de samme som i F#: 2 000 000 steg for en global, 50 000 000 for en test.
  - Alle rene innebygde funksjoner, `show`, `==` og `compare` følger runtimen. `simulate` kjører effektene mot en
    simulert World med de samme hendelsene.
  - Globale verdier beregnes og blir konstanter når det går. Testene kjøres, og det gir de samme feilene og
    advarslene som i F#.
  - **Gjenstår:** å folde lukkede deluttrykk inne i funksjoner (`foldClosed` i F#). Det er en optimalisering.
  - `forgc check <fil> [--target …]` tilsvarer `forg check`. `ForgcErrors` sjekker den mot golden-filene i
    `tests/errors`.
- **F#-kompilatoren er en bootstrapper:** Den skal bare kunne kompilere `compiler/Forgc.forg`. Nye språktrekk,
  optimaliseringer og backender skrives bare i `forgc`.
  - Testene som sammenligner med F#-utskriften (`SelfHostedParser`), var et verktøy mens kompilatoren ble oversatt.
    De fjernes når de står i veien.
  - `ForgcPrograms` bygger alle programmene med `forgc`, kjører dem på .NET, wasmtime og Node og sjekker
    utskriften mot golden-filene. Disse testene og fikspunktene er de som skal bestå videre.
  - wasmtime kjøres med `max-wasm-stack=268435456`, fordi `forgc` ennå har lange kjeder av late uttrykk.
- **Rettet feil:** Posisjonen i `Parsec` ble bygget som en kjede av late uttrykk, én per tegn. En lang strengliteral
  tømte stakken på wasmtime. `satisfy` regner nå ut posisjonen med en gang.
- **Rettet feil:** `Console.print` på wasm mistet alt etter de første 64 kB når stdout var et rør under Node.
  - **Hvorfor:** Node gir `EAGAIN` når røret er fullt, og da ble resten av teksten forkastet.
  - **Nå:** Runtimen skriver på nytt til alt er skrevet. Den prøver igjen ved `EAGAIN` og bruker bare antallet
    skrevne bytes når kallet lykkes.

### Biblioteker med målfiler, callbacks, Json og Http (resten av milepæl 4)
- **Biblioteksmapper med målfiler (§9.6):** `import Http` leser `Http.forg`, eller `Http/module.forg` og målfilen for
  målet. Begge kompilatorene gjør det (`src/Forg.Syntax/Modules.fs` og `compiler/Modules.forg`), og testene sammenligner
  `forg resolve` og `forgc resolve` som før.
  - `--host wasmtime|node` finnes på `forg check`, `build`, `run` og `resolve` og på `forgc resolve`, sammen med
    `--target`. `forg run --target wasm` bruker verten den kjører på.
  - Målene et bibliotek støtter, regnes ut fra filene og bibliotekene det importerer, for `dotnet`, `wasi` på wasmtime,
    `wasi` på Node og `browser`. Testene `tests/errors/library-not-on-target`, `library-missing-member` og
    `library-wrong-type` viser feilmeldingene, og `tests/programs/targetfiles` velger målfil på .NET, wasmtime og Node.
  - `forg parse` og `forgc parse` følger mapper og skriver `module.forg` og alle målfilene.
- **Callbacks (§9.2) på .NET:** En delegattype som returnerer `Task` eller `Task<B>` blir en forg-funksjon med
  `World` til slutt, og runtime lager delegaten (`src/Forg.Runtime/Callbacks.cs`). Testes av
  `tests/programs/callbacks.forg` (`Task.Run`) og `CallbackRule` i testene.
  - Delegater går bare fra forg til .NET. Et medlem som gir en delegat tilbake til forg (`IApplicationBuilder.Build`),
    kan ikke importeres, og feilmeldingen sier hvorfor.
  - Et argument til en callback som kan være `null` (`Nullable<T>`, eller en referansetype merket som nullable), blir
    `Maybe`. Får et annet argument `null`, feiler `Task`-en med en melding som nevner argumentet.
- **Mer fra `import dotnet`:**
  - `get_X` og `set_X` kan importeres ved navn, så egenskaper kan settes (`HttpResponse.set_StatusCode`) og indeksere
    leses (`IHeaderDictionary.get_Item`).
  - Et interface har også medlemmene fra interfacene det arver (`IHeaderDictionary.Keys`).
  - En annotasjon kan bruke en subklasse der .NET venter en basistype eller et interface, som
    `RunExtensions.Run :: WebApplication -> …` der metoden tar `IApplicationBuilder`. Det gjelder også mottakeren av
    en instansmetode (`TextWriter.Write :: StringWriter -> String -> World`).
  - Når både en `char`- og en `string`-overload passer, velges `string`.
  - Typer finnes i alle assemblies i de delte rammeverkene, også ASP.NET Core. Kompilatoren refererer
    `Microsoft.AspNetCore.App`, og et program får det i `runtimeconfig.json` bare når det importerer noe derfra.
- **`simulateValue`** er en ny innebygd funksjon i kjernen (§8.2).
- **`lib/Json`** er ren forg og gir samme resultat på .NET, wasmtime og Node (`tests/programs/jsonlib.forg`).
- **`lib/Http`** (`module.forg` og `dotnet.forg`) kjører på ASP.NET Core (Kestrel), og **`lib/HttpJson.forg`** kobler
  Http og Json. `Servers` i testene starter `tests/servers/http.forg` og sender ekte forespørsler: ruting, 404,
  headere, query, UTF-8 i kroppen, JSON, en handler som aldri svarer og en som krasjer.
- **De innebygde `Http.*` og typen `Request` er fjernet.** Testen deres (`tests/servers/counter.forg`) er erstattet av
  `tests/servers/http.forg`, og `tests/errors-wasm/http-not-on-wasi` viser nå feilen for biblioteket.
- **Rettet feil:** En barriere (`!`) eller `&` skjulte feil i effektene før seg, så programmet endte med kode 0 selv
  om en effekt hadde feilet. Feilen følger nå med videre, og effektene etter barrieren kjøres fortsatt (§5.6).
- **Rettet feil:** Effekter på samme objekt ventet på hverandre i den rekkefølgen de ble lagt på World. En effekt etter
  en `!` kunne da vente på en effekt som `!` selv ventet på, og programmet hang. Regelen i §9.3 er presisert. Ventingen
  holder ingen tråd, så mange effekter på én `Ref` binder ikke opp trådpoolen (`tests/programs/contention.forg`).
- **Abstrakte typer i `<Modul>Sig`** (`T :: type`) må defineres som en type i `module.forg` eller målfilen, ellers lister
  `MISSING MEMBERS` dem. Typen er ikke forseglet: brukere av biblioteket ser hva `T` er.

### Avvik fra designet for Http og Json
- **Ruting:** Listeuttrykk har ikke `...rest`, så ruting skrives `match List.cons req.method req.path [ … ]` og ikke
  `match [req.method, ...req.path] [ … ]`.
- **`Http.pure` heter `Http.pureHandler`**, fordi `pure` er et nøkkelord.
- **Signaturen** som målfilene sjekkes mot, finnes etter navnet (`<Modul>Sig`). En fil kan ikke annoteres med
  `:: HttpSig`, slik skissen viser.
- **`readText` står i `module.forg`.** `Request` har et ekstra felt, `readBody`, som målfilen fyller med effekten som
  leser kroppen. Da kan `simulate`, `get` og `post` lage forespørsler uten vert. Feltet er en grunn til at brukerkode
  ikke skal lage `Request`-literaler.
- **`Config`** har også `address` (standard `0.0.0.0`). `HttpError` er `ReadError String | InvalidBody String`.
- **500:** En handler som aldri svarer, gir 500 med teksten «The handler did not respond.». En handler som krasjer
  før den svarer, gir 500 fra ASP.NET med tom kropp. Kan ikke serveren starte, avslutter programmet med kode 1.
- **Stier og query:** `req.path` er URL-dekodet, også `%2F`. Kestrel dekoder `%25` før resten, så `%252F` blir også
  `/`; biblioteket ser ikke den rå stien, fordi `IHttpRequestFeature.RawTarget` krever en generisk metode.
  I query er `+` et mellomrom. `Http.simulate` dekoder på samme måte, og testene sjekker begge.
- **Tester:** Http-testene ligger i `tests/servers/http.forg` og ikke i `lib/Http/tests.forg`, siden bare .NET finnes ennå.
- **Implicits:** Implisitte parametre velges før typen er kjent. `HttpJson.read req (r -> …)` er derfor tvetydig til
  fortsettelsen annoteres, som `(r::Result<List<Int>, Http.HttpError> -> …)`.
- **Json** har i tillegg `pair`, `describe`, `toValue`, `fromValue` og hjelperne `string`, `float`, `int`, `bool`, `list`,
  `andThen` og `map` for `FromJson`-instanser. `JsonError` er `SyntaxError String | Expected String Value |
  MissingField String`. Heltall skrives uten desimaler, og `NaN` og uendelig blir `null`. Et surrogat uten partner
  i en `\u`-escape blir U+FFFD.
- **Node:** `wasi.node.forg` mangler. Det krever JS-import og asynkrone effekter på wasm (milepæl 5).

Milepælene:

1. **Vertikal skive til .NET:** parser, HM-typer, records, sumtyper, match, generics, lambdaer, World-runtime med
   parallell scheduler og Elm-aktige feilmeldinger.
2. Partiell evaluator med budsjett, compile-time-tester og `simulate`.
3. Moduler som verdier, signaturer, abstrakte typer, implicits og `try`/`?`.
4. .NET-import fra metadata, `export`, `Ref` og hendelseslister, callbacks (§9.2), biblioteker med målfiler (§9.6),
   `lib/Json` og `lib/Http` for `dotnet`.
5. Wasm-backend (WasmGC + WASI). Første del er gjort. Gjenstår: heltall med vilkårlig presisjon og eksakt
   formatering av desimaltall, asynkron overlapp av effekter (JSPI/WASI 0.3), WIT-import, JS-import, `export`,
   DOM og `lib/Http` på Node.
6. Verktøy (LSP, grafvisualisering, REPL, formatter) og self-hosting.
