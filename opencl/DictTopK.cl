/*
 ###################################################################
 ! Copyright (c) 2013-2020, Marc De Graef Research Group/Carnegie Mellon University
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
 ! Top-k selection kernel for the dictionary indexing dot products.
 */

/*
 //--------------------------------------------------------------------------
 //
 // KERNEL: TopK
 //
 //> @brief for each experimental pattern, select the (at most) K largest dot products of
 //> one dictionary batch that exceed that pattern's current threshold
 //
 //> @details One work item per experimental pattern. result holds the InnerProd output,
 //> result[e*stride + d] being the dot product of experimental pattern e with dictionary
 //> pattern d. Only values larger than thr[e] (the smallest value on the host's sorted
 //> list for pattern e) can change that list, so only those are returned: topval/topidx
 //> hold cnt[e] entries per pattern, sorted from large to small, topidx being the 0-based
 //> position in the batch. maxval[e] is the largest dot product of the batch for pattern
 //> e, whether or not it exceeds the threshold.
 //
 //> @param result  dot products [Ne*stride]
 //> @param thr     thresholds [Ne]
 //> @param stride  row length of result
 //> @param Nd      number of dictionary patterns in the batch
 //> @param K       list length
 //> @param topval  selected dot products [Ne*K]
 //> @param topidx  their batch positions [Ne*K]
 //> @param cnt     number of selected values [Ne]
 //> @param maxval  batch maximum [Ne]
 //--------------------------------------------------------------------------
 */
__kernel void TopK(__global const float* result, __global const float* thr, const int stride,
                   const int Nd, const int K, __global float* topval, __global int* topidx,
                   __global int* cnt, __global float* maxval)
{
    const int e = get_global_id(0);
    __global const float* r = result + (size_t)e * (size_t)stride;
    __global float* tv = topval + (size_t)e * (size_t)K;
    __global int*   ti = topidx + (size_t)e * (size_t)K;

    float t  = thr[e];
    float mx = -2.0f;
    int   n  = 0;

    for (int d = 0; d < Nd; ++d) {
        const float v = r[d];
        if (v > mx) mx = v;
        if (v > t) {
            int pos;
            if (n < K) { pos = n; n++; } else { pos = K - 1; }
            while ((pos > 0) && (tv[pos-1] < v)) {
                tv[pos] = tv[pos-1];
                ti[pos] = ti[pos-1];
                pos--;
            }
            tv[pos] = v;
            ti[pos] = d;
            // once the list is full, only values above its smallest entry can still enter
            if ((n == K) && (tv[K-1] > t)) t = tv[K-1];
        }
    }
    cnt[e]    = n;
    maxval[e] = mx;
}
