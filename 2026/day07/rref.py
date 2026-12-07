from sympy import Matrix


def a(path):
    with open(path, "r") as f:
        data = [[int(x) for x in line.strip().split(",")] for line in f if line.strip()]

    matrix = Matrix(data)
    result, pivots = matrix.rref()

    print(result[pivots.index(894), -1], end="")

    return result


a("xmatrix.csv")
print(",", end="")
a("ymatrix.csv")
print()
