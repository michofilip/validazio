# Validazio — TODO po przeglądzie kodu

Warto zachować to, co pokazuje `Example02.scala`: walidatory zdejmują `Option` z wymaganych pól, zbierają błędy niezależnych reguł i przekazują do konstruktora `FooValid` wartości o właściwych typach.

Poniższe propozycje wynikają ze statycznego przeglądu `core`, testów i przykładów. Testów podczas przeglądu nie uruchamiano.

## Priorytety

- [x] **1. Zachować pełną ścieżkę błędu w zagnieżdżonych obiektach.**
  - [x] `ValidationError` łączy przyczynę (`ValidationFailure`) ze ścieżką (`Path`). Segmenty `Field`, `Index` i `Key` zachowują kontekst rodzica oraz położenie dziecka w kolekcji.
  - [x] `ValidationFailureDescriptor` formatuje komunikat. `ValidatorSpec` sprawdza osobno segmenty i tekst błędów z jednego wywołania, m.in. `listOfChildren[1].name` i `mapOfChildren["Ala"].name`.
- [x] **2. Upewnić się, że `sbt test` uruchamia `ValidatorSpec`.**
  W `build.sbt` dodano `"dev.zio" %% "zio-test-sbt" % zioVersion % Test` ([integracja z sbt](https://zio.dev/reference/test/installation)). `sbt test` i `core/testOnly validazio.ValidatorSpec` uruchomiły specyfikację `ValidatorSpec`: 51 testów, 0 niepowodzeń, 0 pominiętych.
- [ ] **3. Odroczyć walidację w `validateZIO`.**
  W `includes.scala` wywołanie `valid.validate(value)` następuje już przy tworzeniu efektu. Objąć całą walidację i konwersję do efektu przez `ZIO.suspendSucceed`. Sprawdzić, że wyjątek z predykatu pojawia się dopiero przy wykonaniu efektu jako defekt, a nie jako błąd walidacji.
- [ ] **4. Doprecyzować, kiedy `when` i `unless` sprawdzają warunek.**
  W `Validator.scala` metody przyjmują `=> Boolean`, ale `WhenValidator` zapamiętuje wynik przy budowie walidatora. Dla stałej konfiguracji z `Example05.scala` przyjmować wprost `Boolean`. Jeśli potrzebne są warunki zależne od rekordu, rozważyć osobny wariant z `In => Boolean` i sprawdzić go na dwóch różnych wejściach tego samego walidatora.

## API i testy składania reguł

- [ ] **5. Zmienić nazwę `flatMap` na `andThen` w `Validator.scala`.** Metoda przyjmuje gotowy `Validator[Out, Out2]`, a nie funkcję wybierającą walidator na podstawie wyniku. Zachować operatory `++`, `>>` i `<<`.
- [ ] **6. Dodać `Validator.fromFunction`** przyjmujący `In => Validation[ValidationFailure, Out]`. Pokazać na przykładzie `Validator[String, Int]`, że `toIntOption` wystarczy wywołać raz, a niepoprawne wejście daje błąd walidacji bez rzucania wyjątku.
- [ ] **7. Uzupełnić `ValidatorSpec.scala` o testy operatorów.** Porównywać bezpośrednio wartości `ValidationFailure`, a treść komunikatów sprawdzać osobno.
  - [ ] `++` zwraca oba błędy, gdy obie reguły zawodzą.
  - [ ] `>>` nie uruchamia drugiej reguły po porażce pierwszej.
  - [ ] `<<` propaguje błąd prawej strony, a przy sukcesie zachowuje wynik lewej.

## Drobne poprawki

- [ ] **8.** Usunąć zbędne `[T: PartialOrd]` z `maxLength` w `includes.scala`.
- [ ] **9.** Rozważyć nazwę `containsRegex` zamiast `regExr`, bo reguła szuka dopasowania we fragmencie tekstu.
- [ ] **10.** Poprawić `then` na `than` w komunikatach porównujących wartości w `ValidationFailureDescriptor.scala` i w oczekiwaniach testów.