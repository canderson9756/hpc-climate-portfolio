import matplotlib.pyplot as plt
from matplotlib.axes._axes import Axes
import numpy as np
from math import pi, exp, sin

def main(filename):
    data = read_csv(filename+'.csv')
    fig, ax = plt.subplots((1), figsize=(10, 7))
    fig, ax = configure_plot(fig, ax)
    plot(ax, 
         data[:,0],
         data[:,1])
    plt.savefig(filename+'.png')
    return

def plot(ax, x, y, title='', colour='blue'):
    ax.scatter(x, y, color=colour)
    ax.set_title(title)
    return

def configure_plot(fig, axs):
    if type(axs) != Axes:            
        for ax in axs:
            ax.grid()
    else:
        axs.grid()
    return fig, axs


def read_csv(filename):
    return np.loadtxt(filename, delimiter=',')

def exact_solution(x):
    return exp(-pi**2 * 0.08) * sin(pi * x)


if __name__ =='__main__':
    main('convergence')