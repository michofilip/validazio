# Validazio — TODO po przeglądzie kodu

Warto zachować to, co pokazuje `Example02.scala`: walidatory zdejmują `Option` z wymaganych pól, zbierają błędy niezależnych reguł i przekazują do konstruktora `FooValid` wartości o właściwych typach.

Poniższe propozycje wynikają ze statycznego przeglądu `core`, testów i przykładów. Testów podczas przeglądu nie uruchamiano.

## Priorytety

- [ ] **1. Zachować pełną ścieżkę błędu w zagnieżdżonych obiektach.**
  W `Example03.scala` etykieta `name` nie zawiera informacji o kolekcji, a `ForEachValidator` nie dodaje indeksu ani klucza. Dwa różne błędy mogą więc dać ten sam komunikat `name is required`.
  - [ ] Przechowywać w `ValidationFailure` ścieżkę złożoną z pól, indeksów i kluczy. Przy składaniu walidatorów dodawać kontekst rodzica bez utraty etykiety dziecka.
  - [ ] Formatowanie ścieżki zostawić `ValidationFailureDescriptor`. Sprawdzić, że błędy z jednego wywołania można rozróżnić jako `listOfChildren[1].name` i `mapOfChildren["Ala"].name`.
- [ ] **2. Upewnić się, że `sbt test` uruchamia `ValidatorSpec`.**
  W `build.sbt` jest `zio-test`, ale brakuje [integracji z sbt](https://zio.dev/reference/test/installation). Dodać `"dev.zio" %% "zio-test-sbt" % zioVersion % Test` i sprawdzić w raporcie nazwę specyfikacji oraz liczbę wykonanych testów, nie tylko kod wyjścia.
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