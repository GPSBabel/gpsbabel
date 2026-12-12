/*
    Matrix operations for GPSBabel.

    Copyright (C) 2025-2026 Robert Lipe, gpsbabel.org

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.

 */

#ifndef MATRIX_H
#define MATRIX_H

#include <ostream>
#include <vector>  // for vector

class Matrix {
public:
    Matrix(int rows, int cols);


    double& operator()(int row, int col);
    const double& operator()(int row, int col) const;

    int rows() const { return rows_; }
    int cols() const { return cols_; }


    static Matrix identity(int size);
    Matrix transpose() const;
    Matrix inverse() const;

    Matrix operator+(const Matrix& other) const;
    Matrix operator-(const Matrix& other) const;
    Matrix operator*(const Matrix& other) const;
    Matrix operator*(double scalar) const;

    Matrix& operator+=(const Matrix& other);
    Matrix& operator-=(const Matrix& other);
    Matrix& operator*=(double scalar);

private:
    int rows_;
    int cols_;
    std::vector<double> data_;
};

Matrix operator*(double scalar, const Matrix& matrix);
std::ostream& operator<<(std::ostream& os, const Matrix& m);

#endif // MATRIX_H
