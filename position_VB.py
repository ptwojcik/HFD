# function returns a position for
# the Volatility breakout approach

import numpy as np


def positionVB(signal,     # signal (pandas Series or array)
               lower,      # lower threshold
               upper,      # upper threshold
               pos_flat,   # vector indicating when position should be 0 (flat)
               strategy):  # type of the strategy: "mom" or "mr"
    """
    Position for the (single) volatility breakout model.

    The position at t is decided with information from t-1:
      mean-reverting version ("mr"):
        flat:  signal > upper -> short (-1),  signal < lower -> long (+1)
        short: stays short until signal < lower, then switches to long
        long:  stays long until signal > upper, then switches to short
      the momentum version ("mom") is the opposite position.
    """
    if strategy not in ["mom", "mr"]:
        raise ValueError("Incorrect strategy parameter. Use 'mom' or 'mr'!")

    # convert to numpy arrays (works for pandas Series, lists and arrays)
    signal = np.asarray(signal, dtype=float)
    lower = np.asarray(lower, dtype=float)
    upper = np.asarray(upper, dtype=float)
    pos_flat = np.asarray(pos_flat)

    # creates a vector with zeros
    position = np.zeros(len(signal))

    # going through signals
    for i in range(1, len(signal)):
        if pos_flat[i] == 1:
            position[i] = 0
        # if any of the values needed for the decision is missing,
        # keep the current position
        elif np.isnan(signal[i-1]) or np.isnan(upper[i-1]) or np.isnan(lower[i-1]):
            position[i] = position[i-1]
        # if the previous position is 0
        elif position[i-1] == 0:
            if signal[i-1] > upper[i-1]:
                position[i] = -1
            elif signal[i-1] < lower[i-1]:
                position[i] = 1
            # otherwise stay flat (position[i] = 0)
        # if the previous position is -1
        elif position[i-1] == -1:
            if signal[i-1] < lower[i-1]:
                position[i] = 1       # switch to long
            else:
                position[i] = -1      # keep short
        # if the previous position is 1
        else:
            if signal[i-1] > upper[i-1]:
                position[i] = -1      # switch to short
            else:
                position[i] = 1       # keep long

    # reverse position for momentum strategy
    if strategy == "mom":
        position = -position

    return position
