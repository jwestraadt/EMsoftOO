/*
 ###################################################################
 ! Copyright (c) 2013-2026, Marc De Graef Research Group/Carnegie Mellon University
 ! All rights reserved.
 !
 ! Redistribution and use in source and binary forms, with or without modification, are
 ! permitted provided that the following conditions are met:
 !
 !     - Redistributions of source code must retain the above copyright notice, this list
 !        of conditions and the following disclaimer.
 !     - Redistributions in binary form must reproduce the above copyright notice, this
 !        list of conditions and the following disclaimer in the documentation and/or
 !        other materials provided with the distribution.
 !     - Neither the names of Marc De Graef, Carnegie Mellon University nor the names
 !        of its contributors may be used to endorse or promote products derived from
 !        this software without specific prior written permission.
 !
 ! THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 ! AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 ! IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 ! ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
 ! LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 ! DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
 ! SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
 ! CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
 ! OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE
 ! USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 ! ###################################################################
 !
 ! EBSDsim.cl: dictionary pattern simulation on the GPU (OpenCL)
 !
 ! One work item computes one detector pixel of one pattern; this is the per-pixel part of
 ! CalcEBSDPatternSingleFull (mod_EBSD.f90): rotate the pixel direction cosines by the
 ! orientation quaternion, project onto the square Lambert grid, and sum the bilinearly
 ! interpolated master pattern over the energy bins, weighted by the detector energy histogram.
 ! The per-pattern steps (minimum subtraction, prefactor, mask, gamma, histogram equalization,
 ! normalization) are done on the host.
 !
 ! All arrays use the Fortran (column-major) layout of the host arrays:
 !   mLPNH, mLPSH (-npx:npx, -npx:npx, 1:nE)
 !   accum        (1:nE, 1:numsx, 1:numsy)
 !   rgx, rgy, rgz(1:numsx, 1:numsy)
 !   quats        (1:4, 1:Nd)
 !   raw          (1:numsx, 1:numsy, 1:Nd)
 */

__kernel void EBSDpattern(__global const float* mLPNH, __global const float* mLPSH,
                          __global const float* accum,
                          __global const float* rgx, __global const float* rgy, __global const float* rgz,
                          __global const float* quats, __global float* raw,
                          const int npx, const int numsx, const int numsy, const int nE,
                          const int Emin, const int Emax)
{
    const float sPi2  = 0.886226925452758f;   // sqrt(pi)/2
    const float sPio2 = 1.253314137315500f;   // sqrt(pi/2)

    const int pix = get_global_id(0);         // pixel index (ii-1) + numsx*(jj-1)
    const int pat = get_global_id(1);         // pattern index
    const int npix = numsx * numsy;

    // orientation quaternion (scalar part first)
    const float q0 = quats[4*pat], q1 = quats[4*pat+1], q2 = quats[4*pat+2], q3 = quats[4*pat+3];

    // active rotation L_p = p v p*, written as the two quaternion products of quatLpd (epsijk = +1)
    const float v1 = rgx[pix], v2 = rgy[pix], v3 = rgz[pix];
    // t = (0,v) * conj(q)
    const float t0 =  v1*q1 + v2*q2 + v3*q3;
    const float t1 =  v1*q0 - v2*q3 + v3*q2;
    const float t2 =  v2*q0 - v3*q1 + v1*q3;
    const float t3 =  v3*q0 - v1*q2 + v2*q1;
    // r = q * t  (vector part)
    float d1 = q0*t1 + q1*t0 + (q2*t3 - q3*t2);
    float d2 = q0*t2 + q2*t0 + (q3*t1 - q1*t3);
    float d3 = q0*t3 + q3*t0 + (q1*t2 - q2*t1);

    // normalize the direction cosines
    const float nrm = sqrt(d1*d1 + d2*d2 + d3*d3);
    d1 /= nrm; d2 /= nrm; d3 /= nrm;

    // sphere to square Lambert projection (Lambert2DSquareInverse)
    float x = 0.0f, y = 0.0f;
    if (fabs(d3) != 1.0f) {
        if (fabs(d2) <= fabs(d1)) {
            const float q = (d1 < 0.0f ? -1.0f : 1.0f) * sqrt(2.0f*(1.0f - fabs(d3)));
            x = q * sPi2;
            y = q * atan(d2/d1) / sPi2;
        } else {
            const float q = (d2 < 0.0f ? -1.0f : 1.0f) * sqrt(2.0f*(1.0f - fabs(d3)));
            x = q * atan(d1/d2) / sPi2;
            y = q * sPi2;
        }
    }
    const float scl = (float)npx;
    x = scl * (x / sPio2);
    y = scl * (y / sPio2);

    // four-point interpolation coordinates (LambertgetInterpolation)
    int nix  = (int)(npx + x) - npx;
    int niy  = (int)(npx + y) - npx;
    int nixp = nix + 1;
    int niyp = niy + 1;
    if (nixp > npx) nixp = nix;
    if (niyp > npx) niyp = niy;
    if (nix < -npx) nix = nixp;
    if (niy < -npx) niy = niyp;
    const float dx  = x - (float)nix;
    const float dy  = y - (float)niy;
    const float dxm = 1.0f - dx;
    const float dym = 1.0f - dy;

    // linear offsets into one energy slice of the master pattern
    const int W = 2*npx + 1;
    const int o00 = (nix  + npx) + W*(niy  + npx);
    const int o10 = (nixp + npx) + W*(niy  + npx);
    const int o01 = (nix  + npx) + W*(niyp + npx);
    const int o11 = (nixp + npx) + W*(niyp + npx);
    const float w00 = dxm*dym, w10 = dx*dym, w01 = dxm*dy, w11 = dx*dy;

    __global const float* mp = (d3 >= 0.0f) ? mLPNH : mLPSH;

    // sum over the energy bins Emin..Emax (1-based, as on the host)
    float s = 0.0f;
    const int kstart = (Emin > 1) ? Emin : 1;
    for (int k = kstart; k <= Emax; ++k) {
        __global const float* m = mp + (size_t)(k-1) * (size_t)W * (size_t)W;
        s += accum[(k-1) + nE*pix] * (m[o00]*w00 + m[o10]*w10 + m[o01]*w01 + m[o11]*w11);
    }

    raw[(size_t)pat * (size_t)npix + pix] = s;
}
