Wpływ czynników socjodemograficznych na dochód

Projekt w R, który bada, jak wiek, wykształcenie i płeć wiążą się z rocznym dochodem, na próbie 200 osób. Obejmuje model regresji wielorakiej, sprawdzenie jego założeń, predykcje oraz analizę korelacji.

Dane zawierają wiek w latach, wykształcenie (podstawowe, średnie lub wyższe), płeć oraz roczny dochód w złotych.

Najpierw przygotowano dane i zbudowano model przewidujący dochód. Następnie sprawdzono współliniowość (VIF), przeanalizowano wykresy diagnostyczne i wykonano test Shapiro-Wilka. Na końcu wyznaczono predykcje z 95% przedziałami ufności i zwizualizowano zależności.

Istotnym predyktorem okazał się wiek: każdy kolejny rok wiąże się ze wzrostem dochodu średnio o około 500,63 zł przy pozostałych zmiennych bez zmian. Nie wykazano istotnego wpływu wykształcenia ani płci. Model jest istotny statystycznie i wyjaśnia około 28,6% zmienności dochodów, a diagnostyka nie wskazała istotnych naruszeń założeń.

Do uruchomienia potrzebne są pakiety car, ggplot2 i corrplot oraz plik dane_regresja1.rds umieszczony w katalogu roboczym.
