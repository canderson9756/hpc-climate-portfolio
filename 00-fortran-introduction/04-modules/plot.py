import matplotlib.pyplot as plt
import numpy as np
from math import pi, exp, sin

def main(filename):
    data = read_csv(filename+'.csv')
    fig, ax = plt.subplots((2), figsize=(15, 12))
    fig.supxlabel('Position')
    fig.supylabel('Energy (?)')
    plot(ax[0],
         data[:, 0], data[:,1],
         'Calculated Results')
    plot(ax[1], 
         data[:, 0], np.array(list(map(exact_solution, data[:, 0]))),
         'Expected Results',
         'orange')
    plt.savefig(filename+'.png')
    return

def plot(ax, x, y, title='', colour='blue'):
    ax.scatter(x, y, color=colour)
    ax.set_title(title)
    return

def read_csv(filename):
    return np.loadtxt(filename, delimiter=',')

def exact_solution(x):
    return exp(-pi**2 * 0.08) * sin(pi * x)

if __name__ =='__main__':
    main('results')