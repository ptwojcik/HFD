import numpy as np

def position_doubleVB(signal,         # sygnał strategii
                      lower_entry,    # dolna bariera wejścia
                      higher_entry,   # górna bariera wejścia
                      lower_exit,     # dolna bariera wyjścia
                      higher_exit,    # górna bariera wyjścia
                      pos_flat,       # wektor 0/1: gdzie pozycja ma być 0
                      strategy):      # 'mom' lub 'mr'
    """
    Zwraca pozycję wg podejścia Double Volatility Breakout.
    """

    # Sprawdzenie poprawności strategii
    if strategy not in ["mom", "mr"]:
        print("Niepoprawny parametr strategii. Użyj 'mom' lub 'mr'!")
        return None

    # Inicjalizacja wektora pozycji
    position = np.zeros(len(signal))

    # Główna pętla (zaczynamy od i = 1)
    for i in range(1, len(signal)):
        if pos_flat[i] == 1:
            position[i] = 0
        else:
            if not np.isnan(signal[i-1]) and not np.isnan(lower_entry[i-1]) \
               and not np.isnan(higher_entry[i-1]) and not np.isnan(lower_exit[i-1]) \
               and not np.isnan(higher_exit[i-1]):

                prev_pos = position[i-1]
                s = signal[i-1]

                if prev_pos == 0:
                    if s > higher_entry[i-1]:
                        position[i] = 1
                    elif s < lower_entry[i-1]:
                        position[i] = -1

                elif prev_pos == 1:
                    if s > lower_exit[i-1]:
                        position[i] = 1
                    elif lower_entry[i-1] <= s <= lower_exit[i-1]:
                        position[i] = 0
                    elif s < lower_entry[i-1]:
                        position[i] = -1

                elif prev_pos == -1:
                    if s < higher_exit[i-1]:
                        position[i] = -1
                    elif higher_exit[i-1] <= s <= higher_entry[i-1]:
                        position[i] = 0
                    elif s > higher_entry[i-1]:
                        position[i] = 1
            else:
                # Brak danych → utrzymujemy poprzednią pozycję
                position[i] = position[i-1]

    # Odwrócenie pozycji dla strategii momentum
    if strategy == "mom":
        position = -position

    return position
