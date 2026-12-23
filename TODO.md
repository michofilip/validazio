# Validazio — TODO po przeglądzie kodu

Warto zachować to, co pokazuje `Example02.scala`: walidatory zdejmują `Option` z wymaganych pól, zbierają błędy niezależnych reguł i przekazują do konstruktora `FooValid` wartości o właściwych typach.

Poniższe propozycje wynikają ze statycznego przeglądu `core`, testów i przykładów. Testów podczas przeglądu nie uruchamiano.

## Priorytety

- [x] **1. Zachować pełną ścieżkę błędu w zagnieżdżonych obiektach.**
  - [x] `ValidationError` łączy przyczynę (`ValidationFailure`) ze ścieżką (`Path`). Segmenty `Field`, `Index` i `Key` zachowują kontekst rodzica oraz położenie dziecka w kolekcji.
  - [x] `ValidationFailureDescriptor` formatuje komunikat. `ValidatorSpec` sprawdza osobno segmenty i tekst błędów z jednego wywołania, m.in. `listOfChildren[1].name` i `mapOfChildren["Ala"].name`.
- [x] **2. Upewnić się, że `sbt test` uruchamia `ValidatorSpec`.**
  W `build.sbt` dodano `"dev.zio" %% "zio-test-sbt" % zioVersion % Test` ([integracja z sbt](https://zio.dev/reference/test/installation)). `sbt test` i `core/testOnly validazio.ValidatorSpec` uruchomiły specyfikację `ValidatorSpec`: 51 testów, 0 niepowodzeń, 0 pominiętych.
- [x] **3. Odroczyć walidację w `validateZIO`.**
  `includes.scala` obejmuje walidację i konwersję do efektu przez `ZIO.suspendSucceed`. Testy sprawdzają ponowne wykonanie walidacji oraz to, że wyjątek z predykatu pojawia się przy wykonaniu jako defekt, a `false` pozostaje błędem walidacji.
- [x] **4. Doprecyzować, kiedy `when` i `unless` sprawdzają warunek.**
  Warianty przyjmujące `Boolean` ustalają warunek przy budowie walidatora, a warianty z `In => Boolean` sprawdzają go dla każdego wejścia. `Example05.scala` przekazuje stałe porównania środowiska bez jawnego typu `In`; `ValidatorSpec` sprawdza oba warianty, pominięcie reguły i propagację ścieżki błędu.

## API i testy składania reguł

- [x] **5. Zmienić nazwę `flatMap` na `andThen` w `Validator.scala`.** Metoda przyjmuje gotowy `Validator[Out, Out2]`, a nie funkcję wybierającą walidator na podstawie wyniku. Zachować operatory `++`, `>>` i `<<`.
- [x] **6. Dodać `Validator.fromFunction`** przyjmujący `In => Validation[ValidationFailure, Out]`.
  W `Example07.scala` walidator `Validator[String, Int]` wywołuje `toIntOption` raz na każde wejście. Dla niepoprawnego tekstu zwraca błąd walidacji `InvalidInteger` zamiast rzucać wyjątek.
- [x] **7. Uzupełnić `ValidatorSpec.scala` o testy operatorów.** Porównywać bezpośrednio wartości `ValidationFailure`, a treść komunikatów sprawdzać osobno.
  - [x] `++` zwraca oba błędy, gdy obie reguły zawodzą.
  - [x] `>>` nie uruchamia drugiej reguły po porażce pierwszej.
  - [x] `<<` propaguje błąd prawej strony, a przy sukcesie zachowuje wynik lewej.
  - [x] `flatMap` wybiera kolejny walidator na podstawie wyniku `required`: `minLength(5)` dla tekstu zaczynającego się od `#`, a `minLength(3)` dla pozostałych tekstów (jak w `Example06.scala`). Dla `None` zwraca błąd `Required` bez wywołania funkcji wyboru.

## Drobne poprawki

- [ ] **8.** Usunąć zbędne `[T: PartialOrd]` z `maxLength` w `includes.scala`.
- [ ] **9.** Rozważyć nazwę `containsRegex` zamiast `regExr`, bo reguła szuka dopasowania we fragmencie tekstu.
- [ ] **10.** Poprawić `then` na `than` w komunikatach porównujących wartości w `ValidationFailureDescriptor.scala` i w oczekiwaniach testów.