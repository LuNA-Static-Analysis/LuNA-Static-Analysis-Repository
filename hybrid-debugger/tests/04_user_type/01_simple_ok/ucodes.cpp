#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include "ucenv.h"

using namespace luna::ucenv;

extern "C" {
    void c_set_int(OutputDF &x, int val) {
        x = val;
    }

#pragma adapt user_type(v, vector)
    void c_init_f4(OutputDF &v, double v0, double v1, double v2, double v3) {
        auto vec = v.create<double>(4);
        vec[0] = v0;
        vec[1] = v1;
        vec[2] = v2;
        vec[3] = v3;
    }

#pragma adapt user_type(m, matrix)
    void c_fill_f4x4(OutputDF &m, double fill) {
        auto mat = m.create<double>(16);
        for (int i = 0; i < 16; i++) {
            mat[i] = fill;
        }
    }

#pragma adapt user_type(m, matrix)
#pragma adapt user_type(v, vector)
#pragma adapt user_type(r, vector)
    void c_mul_f4x4_f4(const InputDF &m, const InputDF &v, OutputDF &r) {
        auto mat = m.getData<double>();
        auto vec = v.getData<double>();
        auto result = r.create<double>(4);

        for (int i = 0; i < 4; i++) {
            result[i] = 0;
            for (int j = 0; j < 4; j++) {
                result[i] += mat[4*i+j]*vec[j];
            }
        }
    }

#pragma adapt user_type(v, vector)
    void c_print_f4(const InputDF &v) {
        auto vec = v.getData<double>();

        printf("f4{%.2lf, %.2lf, %.2lf, %.2lf}\n", vec[0], vec[1], vec[2], vec[3]);
    }
}