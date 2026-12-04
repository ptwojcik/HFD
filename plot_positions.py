# functions drawing the strategy frameworks (price, indicators)
# with positions shown as a coloured background, for a single day
#
#   plot_positions_ma   -- price and one moving average (1MA strategy)
#   plot_positions_2mas -- price, fast and slow moving average (2MAs strategy)
#   plot_positions_vb   -- signal with lower and upper threshold (volatility breakout)
#

import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
from matplotlib.patches import Patch

POS_COLORS = {-1: 'red', 0: 'gray', 1: 'green'}
POS_LABELS = {-1: 'short', 0: 'flat', 1: 'long'}


def _select_day(data_plot, date_plot, cols):
    """Filters data to one day and keeps the selected columns."""
    day = data_plot.loc[data_plot.index.date == pd.to_datetime(date_plot).date(), cols]
    if day.empty:
        raise ValueError(f"No data for {date_plot}")
    return day


def _shade_positions(ax, position):
    """Coloured background: pos_t is held over (t-1, t]."""
    times = position.index
    segment = (position != position.shift()).cumsum()   # blocks of equal position
    for _, block in position.groupby(segment):
        value = block.iloc[0]
        if pd.isna(value):
            continue                                     # missing position -> white
        i0 = times.get_loc(block.index[0])
        start = times[i0 - 1] if i0 > 0 else times[0]
        ax.axvspan(start, block.index[-1], color=POS_COLORS.get(int(value), 'white'),
                   alpha=0.2, linewidth=0)


def _finish(ax, fig, title, ylabel, tick_minutes, save_graph, file_name, rotation=0):
    """Title, axes, legend, time ticks, saving and showing the figure."""
    ax.set_title(title)
    ax.set_xlabel("Time")
    ax.set_ylabel(ylabel)

    handles, labels = ax.get_legend_handles_labels()
    by_label = dict(zip(labels, handles))                # remove duplicates
    handles = list(by_label.values()) + [
        Patch(color=POS_COLORS[k], alpha=0.3, label=POS_LABELS[k]) for k in (1, -1, 0)]
    ax.legend(handles=handles, loc='upper left', fontsize=8, ncol=2)

    ax.xaxis.set_major_locator(mdates.MinuteLocator(byminute=range(0, 60, tick_minutes)))
    ax.xaxis.set_major_formatter(mdates.DateFormatter('%H:%M'))
    plt.setp(ax.get_xticklabels(), rotation=rotation)

    fig.tight_layout()
    if save_graph:
        if file_name is None:
            raise ValueError("You have to provide a file_name if save_graph=True")
        fig.savefig(file_name, bbox_inches='tight', dpi=300)
    plt.show()
    return ax


#-----------------------------------------------
# function plot_positions_ma

def plot_positions_ma(data_plot,      # DataFrame with DatetimeIndex
                      date_plot,      # Date as string 'YYYY-MM-DD'
                      col_price,      # name of the column with price
                      col_ma,         # name of the column with MA/median
                      col_pos,        # name of the column with position (-1, 0, 1)
                      title,          # title of the plot
                      save_graph=False,
                      width=10,
                      height=6,
                      file_name=None):
    """
    Draws a price chart with MA and positions (colored background).
    """
    day = _select_day(data_plot, date_plot, [col_price, col_ma, col_pos])

    fig, ax = plt.subplots(figsize=(width, height))
    _shade_positions(ax, day[col_pos])
    ax.plot(day.index, day[col_price], color='black', label='Price')
    ax.plot(day.index, day[col_ma], color='blue', label='MA', linewidth=1.5)

    return _finish(ax, fig, title, "Price / signal", 30, save_graph, file_name)


#-----------------------------------------------
# function plot_positions_2mas

def plot_positions_2mas(data_plot,      # DataFrame with DatetimeIndex
                        date_plot,      # Date as string 'YYYY-MM-DD'
                        col_price,      # name of the column with the price
                        col_fma,        # name of the column with the fast moving average
                        col_sma,        # name of the column with the slow moving average
                        col_pos,        # name of the column with position (-1, 0, 1)
                        title,          # title of the plot
                        save_graph=False,
                        width=10,
                        height=6,
                        file_name=None):
    """
    Draws a chart of price, two averages (fast and slow) and positions as a colored background.
    """
    day = _select_day(data_plot, date_plot, [col_price, col_fma, col_sma, col_pos])

    fig, ax = plt.subplots(figsize=(width, height))
    _shade_positions(ax, day[col_pos])
    ax.plot(day.index, day[col_price], color='gray', label='Price')
    ax.plot(day.index, day[col_fma], color='blue', label='Fast MA', linewidth=1.5)
    ax.plot(day.index, day[col_sma], color='darkgreen', label='Slow MA', linewidth=1.5)

    return _finish(ax, fig, title, "Price / signal", 30, save_graph, file_name)


#-----------------------------------------------------
# function plot_positions_vb

def plot_positions_vb(data_plot,       # DataFrame with DatetimeIndex
                      date_plot,       # Date as string 'YYYY-MM-DD'
                      col_signal,      # name of the column with the signal
                      col_upper,       # name of the column with the upper boundary
                      col_lower,       # name of the column with the lower boundary
                      col_pos,         # name of the column with position (-1, 0, 1)
                      title,           # title of the plot
                      save_graph=False,
                      width=10,
                      height=6,
                      file_name=None):
    """
    Draws a signal graph with a range (upper/lower) and background by position.
    """
    day = _select_day(data_plot, date_plot, [col_signal, col_upper, col_lower, col_pos])

    fig, ax = plt.subplots(figsize=(width, height))
    _shade_positions(ax, day[col_pos])
    # we draw the signal and the range (lower and upper line)
    ax.plot(day.index, day[col_signal], color='black', label='Signal')
    ax.plot(day.index, day[col_upper], color='blue', linewidth=1.5, label='Upper bound')
    ax.plot(day.index, day[col_lower], color='blue', linewidth=1.5, label='Lower bound')

    return _finish(ax, fig, title, "Signal", 15, save_graph, file_name, rotation=45)
