# forg

Forg er et lazy, rent funksjonelt språk der sideeffekter bygges opp som en graf i en `World`-verdi.
Når et entrypoint returnerer en `World`, kjøres grafen med så mye parallellisme som avhengighetene tillater.
Språket har to backender, .NET og WebAssembly, og målene `dotnet`, `wasi` og `browser`.
Biblioteker som `Parsec`, og etter hvert `Http` og `Json`, ligger i [lib/](lib/README.md).

```
Hello = module where [
  main world::World =
    File.readText "a.txt" (a ->
    File.readText "b.txt" (b ->
    try Console.print "{a?}{b?}"
    catch (e -> Console.print "Feil: {e}"))) world      # a og b leses parallelt
]
```

Språket er under redesign. Se [docs/SPEC.md](docs/SPEC.md) for språkdesignet og implementasjonsstatus.
