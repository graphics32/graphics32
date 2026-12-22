Benchmark results (Intel(R) Core(TM) i5-9400F CPU @ 2.90GHz)

```
Run on (6 X 2904,01 MHz CPU s)
CPU Caches:
  L1 Data 32 K (x6)
  L1 Instruction 32 K (x6)
  L2 Unified 256 K (x6)
  L3 Unified 9216 K (x1)
```

- Errors: number of pixels that differ from the reference implementation (Blend unit test), Error %: percentage of the tested pixels, Max error: largest difference of a single channel.
- Where 32-bit and 64-bit differ, both are shown as 32-bit / 64-bit.
- `-`: no unit test for this function.
- The `*_Float_Sanyin_2` functions are exact: they were checked against an exact integer implementation for all combinations of F and B (0 differences). Their few differences in the table come from rounding in the reference implementation; `MergeMem_Pas` and `MergeLine_Pas` show the same differences.
- BlendLineEx: the unit test only blends white over black. For that case a weight rounded to 0..255 is exact, so the `BlendLineEx_*_Sanyin` functions show 0 errors there. Over all combinations of F, B, Fa and M they differ from the exact result in 25.7% of the pixels, the `*_Sanyin_2` functions in 0.51%, the `*_Sanyin_3` functions in 0.60% (0.40% without alpha), and `BlendLineEx_SSE41_Float_Sanyin` in none. The `*_Sanyin_3` functions keep an opaque background opaque; the `*_Sanyin` and `*_Sanyin_2` functions blend the alpha like a color.
- Times: CPU time per benchmark iteration, `Benchmark.Blend.Generic -benchmark:1`.

### BlendMem

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendMem\_SSE41\_Sanyin | **0** | **0%** | **0** | **6,40 ms** | 8,37 ms | 4,15 ms | **4,73 ms** |
| BlendMem\_SSE2\_Sanyin | **0** | **0%** | **0** | 6,74 ms | **8,31 ms** | **4,15 ms** | 4,77 ms |
| BlendMem\_SSE2 | 22.695 | 34,6% | 1 | 7,94 ms | 8,73 ms | 4,83 ms | 4,80 ms |
| BlendMem\_Pas\_Sanyin | **0** | **0%** | **0** | 13,3 ms | 13,1 ms | 6,50 ms | 6,00 ms |
| BlendMem\_Pas | **0** | **0%** | **0** | 12,1 ms | 14,4 ms | 6,27 ms | 6,63 ms |

### MergeMem

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| MergeMem\_SSE41\_Table\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | **11,2 ms** | 13,6 ms | **5,28 ms** | 5,66 ms |
| MergeMem\_SSE2\_Table\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 11,8 ms | **13,1 ms** | 5,65 ms | **5,56 ms** |
| MergeMem\_SSE41\_Sanyin\_4 | 3.083 / 3.075 | 0,3% / 0,3% | 1 | 12,6 ms | 14,9 ms | 5,66 ms | 5,88 ms |
| MergeMem\_SSE41\_Float\_Sanyin\_2 | 119 / 27 | < 0,1% / < 0,1% | 1 | 12,8 ms | 15,1 ms | 5,48 ms | 5,90 ms |
| MergeMem\_SSE41\_Float\_Sanyin | 105 / 41 | < 0,1% / < 0,1% | 1 | 13,4 ms | 14,6 ms | 5,67 ms | 5,79 ms |
| MergeMem\_SSE2\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 12,9 ms | 15,2 ms | 5,82 ms | 6,00 ms |
| MergeMem\_SSE2\_Float\_Sanyin\_2 | 119 / 27 | < 0,1% / < 0,1% | 1 | 13,0 ms | 15,2 ms | 5,63 ms | 5,94 ms |
| MergeMem\_SSE41\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 13,0 ms | 15,2 ms | 5,83 ms | 5,94 ms |
| MergeMem\_SSE41\_Table\_Sanyin | 241.514 / 241.525 | 24,6% / 24,6% | 4 | 14,4 ms | 14,8 ms | 6,32 ms | 5,67 ms |
| MergeMem\_SSE2\_Sanyin\_4 | 3.083 / 3.075 | 0,3% / 0,3% | 1 | 13,5 ms | 15,9 ms | 5,68 ms | 6,10 ms |
| MergeMem\_SSE2\_Table\_Sanyin | 241.514 / 241.525 | 24,6% / 24,6% | 4 | 14,9 ms | 15,0 ms | 6,33 ms | 5,93 ms |
| MergeMem\_SSE41 | 387.524 / 387.492 | 39,4% / 39,4% | 5 | 14,3 ms | 16,5 ms | 5,98 ms | 6,24 ms |
| MergeMem\_SSE2\_Float\_Sanyin | 105 / 41 | < 0,1% / < 0,1% | 1 | 14,9 ms | 16,1 ms | 5,82 ms | 6,14 ms |
| MergeMem\_Pas | 119 / 27 | < 0,1% / < 0,1% | 1 | 15,0 ms | 17,1 ms | 7,16 ms | 7,20 ms |

### BlendMems

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendMems\_SSE41\_Sanyin | **0** | **0%** | **0** | **2,68 ms** | **2,66 ms** | **0,019 ms** | **0,017 ms** |
| BlendMems\_SSE2\_Sanyin | **0** | **0%** | **0** | 2,71 ms | 2,86 ms | 0,019 ms | 0,018 ms |
| BlendMems\_SSE2 | 130 | 8,4% | 1 | 4,56 ms | 4,59 ms | 0,024 ms | 0,023 ms |
| BlendMems\_ASM | 128 | 8,3% | 1 | 16,0 ms | 15,9 ms | 0,068 ms | 0,066 ms |
| BlendMems\_Pas | **0** | **0%** | **0** | 18,6 ms | 21,7 ms | 0,175 ms | 0,202 ms |

### MergeMems

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| MergeMems\_SSE41\_Sanyin\_4 | **0** | **0%** | **0** | **10,5 ms** | **10,5 ms** | **0,043 ms** | **0,041 ms** |
| MergeMems\_SSE2\_Sanyin\_4 | **0** | **0%** | **0** | 12,7 ms | 12,6 ms | 0,051 ms | 0,047 ms |
| MergeMems\_SSE41\_Float\_Sanyin\_2 | **0** | **0%** | **0** | 14,0 ms | 13,8 ms | 0,053 ms | 0,051 ms |
| MergeMems\_SSE2\_Float\_Sanyin\_2 | **0** | **0%** | **0** | 14,0 ms | 14,1 ms | 0,053 ms | 0,051 ms |
| MergeMems\_Pas | **0** | **0%** | **0** | 42,7 ms | 43,3 ms | 0,228 ms | 0,226 ms |

### BlendMemEx

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendMemEx\_SSE41\_Sanyin\_2 | 2.946 | 0,6% | 1 | 8,32 ms | **9,28 ms** | 4,79 ms | **5,28 ms** |
| BlendMemEx\_SSE41\_Sanyin | 93.939 | 17,9% | 1 | 7,94 ms | 9,77 ms | 4,58 ms | 5,60 ms |
| BlendMemEx\_SSE2\_Sanyin | 93.939 | 17,9% | 1 | 7,97 ms | 9,80 ms | 4,59 ms | 5,61 ms |
| BlendMemEx\_SSE41\_Float\_Sanyin | **0** | **0%** | **0** | **7,64 ms** | 10,2 ms | **4,48 ms** | 5,87 ms |
| BlendMemEx\_SSE2\_Sanyin\_2 | 2.946 | 0,6% | 1 | 9,11 ms | 10,1 ms | 5,24 ms | 5,75 ms |
| BlendMemEx\_ASM | 170.860 | 32,6% | 2 | 11,7 ms | 12,7 ms | 6,08 ms | 6,64 ms |
| BlendMemEx\_Pas | 93.939 | 17,9% | 1 | 13,6 ms | 13,8 ms | 7,75 ms | 7,48 ms |
| BlendMemEx\_Pas\_Sanyin | **0** | **0%** | **0** | 17,5 ms | 18,1 ms | 9,51 ms | 9,63 ms |

### BlendLine

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendLine\_SSE41\_Sanyin\_2 | **0** | **0%** | **0** | **6,73 ms** | **6,69 ms** | **0,042 ms** | 0,044 ms |
| BlendLine\_SSE41\_Sanyin | **0** | **0%** | **0** | 7,06 ms | 7,12 ms | 0,072 ms | 0,071 ms |
| BlendLine\_SSE2\_Sanyin\_2 | **0** | **0%** | **0** | 7,85 ms | 7,83 ms | 0,044 ms | **0,043 ms** |
| BlendLine\_SSE2\_Sanyin | **0** | **0%** | **0** | 8,01 ms | 7,97 ms | 0,079 ms | 0,079 ms |
| BlendLine\_SSE2 | 253 | 49,4% | 1 | 10,4 ms | 10,6 ms | 0,102 ms | 0,101 ms |
| BlendLine\_SSE41 | 253 | 49,4% | 1 | 11,5 ms | 11,5 ms | 0,061 ms | 0,056 ms |
| BlendLine\_Pas | **0** | **0%** | **0** | 21,8 ms | 19,6 ms | 0,204 ms | 0,184 ms |
| BlendLine\_ASM | 252 | 49,2% | 1 | 32,0 ms | 36,6 ms | 0,174 ms | 0,177 ms |

### MergeLine

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| MergeLine\_SSE41\_Sanyin\_5 | 2.969 / 2.966 | 0,3% / 0,3% | 1 | **12,3 ms** | **12,3 ms** | **0,057 ms** | **0,060 ms** |
| MergeLine\_SSE41\_Sanyin\_4 | 2.967 / 2.964 | 0,3% / 0,3% | 1 | 14,7 ms | 14,7 ms | 0,071 ms | 0,063 ms |
| MergeLine\_SSE2\_Sanyin\_5 | 2.969 / 2.966 | 0,3% / 0,3% | 1 | 15,9 ms | 15,9 ms | 0,069 ms | 0,069 ms |
| MergeLine\_SSE2\_Sanyin\_4 | 2.967 / 2.964 | 0,3% / 0,3% | 1 | 17,8 ms | 17,7 ms | 0,080 ms | 0,086 ms |
| MergeLine\_SSE41\_Float\_Sanyin\_2 | 12 / 5 | < 0,1% / < 0,1% | 1 | 18,1 ms | 18,1 ms | 0,078 ms | 0,080 ms |
| MergeLine\_SSE2\_Float\_Sanyin\_2 | 12 / 5 | < 0,1% / < 0,1% | 1 | 18,6 ms | 18,3 ms | 0,080 ms | 0,079 ms |
| MergeLine\_SSE41\_Float\_Sanyin | 13 / 4 | < 0,1% / < 0,1% | 1 | 20,7 ms | 20,1 ms | 0,086 ms | 0,082 ms |
| MergeLine\_SSE2\_Float\_Sanyin | 13 / 4 | < 0,1% / < 0,1% | 1 | 23,3 ms | 22,5 ms | 0,094 ms | 0,093 ms |
| MergeLine\_SSE41\_Table\_Sanyin\_2 | 2.965 / 2.962 | 0,3% / 0,3% | 1 | 26,3 ms | 26,3 ms | 0,245 ms | 0,246 ms |
| MergeLine\_SSE2\_Table\_Sanyin\_2 | 2.965 / 2.962 | 0,3% / 0,3% | 1 | 27,3 ms | 27,2 ms | 0,254 ms | 0,252 ms |
| MergeLine\_SSE41\_Table\_Sanyin | 211.907 / 211.905 | 21,6% / 21,6% | 2 | 31,8 ms | 31,7 ms | 0,294 ms | 0,294 ms |
| MergeLine\_SSE2\_Table\_Sanyin | 211.907 / 211.905 | 21,6% / 21,6% | 2 | 31,9 ms | 31,8 ms | 0,296 ms | 0,297 ms |
| MergeLine\_Pas | 12 / 5 | < 0,1% / < 0,1% | 1 | 43,4 ms | 46,3 ms | 0,236 ms | 0,251 ms |
| MergeLine\_SSE41 | 431.191 / 431.188 | 43,9% / 43,9% | 3 | 45,8 ms | 49,7 ms | 0,166 ms | 0,180 ms |

### BlendLineEx

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendLineEx\_SSE41\_Sanyin\_3 | 35 | 0,3% | 1 | **7,69 ms** | **7,70 ms** | **0,059 ms** | **0,060 ms** |
| BlendLineEx\_SSE2\_Sanyin\_3 | 35 | 0,3% | 1 | 9,48 ms | 9,49 ms | 0,079 ms | 0,073 ms |
| BlendLineEx\_SSE41\_Sanyin\_2 | 35 | 0,3% | 1 | 10,5 ms | 10,6 ms | 0,102 ms | 0,101 ms |
| BlendLineEx\_SSE41\_Sanyin | **0** | **0%** | **0** | 11,0 ms | 11,0 ms | 0,107 ms | 0,106 ms |
| BlendLineEx\_SSE2\_Sanyin | **0** | **0%** | **0** | 11,1 ms | 11,1 ms | 0,107 ms | 0,106 ms |
| BlendLineEx\_SSE41\_Sanyin\_SkipTransp | **0** | **0%** | **0** | 11,6 ms | 11,7 ms | 0,087 ms | 0,086 ms |
| BlendLineEx\_SSE2\_Sanyin\_SkipTransp | **0** | **0%** | **0** | 12,2 ms | 12,9 ms | 0,091 ms | 0,094 ms |
| BlendLineEx\_SSE2\_Sanyin\_2 | 35 | 0,3% | 1 | 13,6 ms | 13,7 ms | 0,130 ms | 0,130 ms |
| BlendLineEx\_SSE41\_Float\_Sanyin | **0** | **0%** | **0** | 16,0 ms | 16,0 ms | 0,150 ms | 0,150 ms |
| BlendLineEx\_SSE2 | 2.705 | 26,4% | 2 | 23,0 ms | 22,8 ms | 0,167 ms | 0,165 ms |
| BlendLineEx\_Pas | **0** | **0%** | **0** | 27,8 ms | 25,1 ms | 0,260 ms | 0,230 ms |

### BlendLineRGB

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendLineRGB\_SSE41 | **0** | **0%** | **0** | **6,70 ms** | **6,96 ms** | **0,007 ms** | **0,007 ms** |
| BlendLineRGB\_SSE2 | **0** | **0%** | **0** | 8,66 ms | 9,28 ms | 0,012 ms | 0,012 ms |
| BlendLineRGB\_Pas | **0** | **0%** | **0** | 28,3 ms | 26,0 ms | 0,050 ms | 0,035 ms |
| BlendLineRGB\_Pas\_Sanyin | **0** | **0%** | **0** | 44,5 ms | 38,7 ms | 0,039 ms | 0,034 ms |

### BlendReg

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendReg\_SSE41 | **0** | **0%** | **0** | **6,33 ms** | 8,86 ms | **4,10 ms** | **4,95 ms** |
| BlendReg\_SSE2 | **0** | **0%** | **0** | 6,67 ms | **8,86 ms** | 4,14 ms | 4,98 ms |
| BlendReg\_ASM | 22.696 | 34,6% | 1 | 10,9 ms | 11,9 ms | 5,18 ms | 6,19 ms |
| BlendReg\_Pas\_Sanyin | **0** | **0%** | **0** | 11,7 ms | 12,7 ms | 5,68 ms | 6,61 ms |
| BlendReg\_Pas | **0** | **0%** | **0** | 22,4 ms | 21,1 ms | 9,09 ms | 9,02 ms |

### MergeReg

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| MergeReg\_SSE41\_Table\_Sanyin\_4 | 3.081 / 3.073 | 0,3% / 0,3% | 1 | **11,2 ms** | **13,0 ms** | 5,16 ms | **5,82 ms** |
| MergeReg\_SSE2\_Table\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 11,9 ms | 13,6 ms | 5,24 ms | 6,07 ms |
| MergeReg\_SSE41\_Table\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 12,7 ms | 13,3 ms | 5,53 ms | 6,18 ms |
| MergeReg\_SSE2\_Table\_Sanyin\_5 | 399.210 / 399.184 | 40,6% / 40,6% | 2 | 12,5 ms | 13,5 ms | **5,15 ms** | 6,10 ms |
| MergeReg\_SSE41\_Sanyin\_4 | 3.083 / 3.075 | 0,3% / 0,3% | 1 | 11,8 ms | 14,7 ms | 5,36 ms | 6,01 ms |
| MergeReg\_SSE41\_Float\_Sanyin | 105 / 41 | < 0,1% / < 0,1% | 1 | 11,8 ms | 15,0 ms | 5,20 ms | 6,10 ms |
| MergeReg\_SSE41\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 12,5 ms | 15,1 ms | 5,40 ms | 6,11 ms |
| MergeReg\_SSE41\_Float\_Sanyin\_2 | 119 / 27 | < 0,1% / < 0,1% | 1 | 12,4 ms | 15,1 ms | 5,35 ms | 6,10 ms |
| MergeReg\_SSE2\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 12,6 ms | 15,5 ms | 5,42 ms | 6,29 ms |
| MergeReg\_SSE41\_Table\_Sanyin\_5 | 399.210 / 399.184 | 40,6% / 40,6% | 2 | 14,1 ms | 14,2 ms | 5,69 ms | 6,26 ms |
| MergeReg\_SSE2\_Sanyin\_4 | 3.083 / 3.075 | 0,3% / 0,3% | 1 | 12,4 ms | 15,9 ms | 5,39 ms | 6,13 ms |
| MergeReg\_SSE2\_Float\_Sanyin\_2 | 119 / 27 | < 0,1% / < 0,1% | 1 | 12,5 ms | 15,9 ms | 5,39 ms | 6,27 ms |
| MergeReg\_SSE2\_Table\_Sanyin | 241.515 / 241.526 | 24,6% / 24,6% | 4 | 13,2 ms | 15,5 ms | 5,71 ms | 6,25 ms |
| MergeReg\_SSE41\_Table\_Sanyin | 241.515 / 241.526 | 24,6% / 24,6% | 4 | 14,0 ms | 15,3 ms | 5,74 ms | 6,32 ms |
| MergeReg\_Pas\_Table\_Sanyin\_6 | 188.988 / 188.979 | 19,2% / 19,2% | 1 | 14,1 ms | 16,0 ms | 5,97 ms | 6,53 ms |
| MergeReg\_SSE41 | 387.525 / 387.493 | 39,4% / 39,4% | 5 | 14,1 ms | 16,4 ms | 5,69 ms | 6,46 ms |
| MergeReg\_SSE2\_Float\_Sanyin | 105 / 41 | < 0,1% / < 0,1% | 1 | 13,7 ms | 17,5 ms | 5,37 ms | 6,62 ms |
| MergeReg\_SSE2 | 859.368 / 859.367 | 87,4% / 87,4% | 1 | 14,9 ms | 18,0 ms | 6,00 ms | 6,77 ms |
| MergeReg\_Pas | 241.515 / 241.526 | 24,6% / 24,6% | 4 | 24,9 ms | 26,5 ms | 9,10 ms | 9,33 ms |

### ColorAdd

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorAdd\_SSE2 | - | - | - | **5,84 ms** | **7,22 ms** | **3,30 ms** | **4,10 ms** |
| ColorAdd\_Pas\_Sanyin | - | - | - | 9,49 ms | 10,6 ms | 5,61 ms | 6,02 ms |
| ColorAdd\_Pas | - | - | - | 21,2 ms | 22,1 ms | 12,2 ms | 12,5 ms |

### ColorSub

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorSub\_SSE2 | - | - | - | **5,61 ms** | **7,19 ms** | **3,25 ms** | **4,13 ms** |
| ColorSub\_Pas\_Sanyin | - | - | - | 9,50 ms | 10,3 ms | 5,50 ms | 5,84 ms |
| ColorSub\_Pas | - | - | - | 19,5 ms | 20,2 ms | 10,9 ms | 11,4 ms |

### ColorDiv

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorDiv\_SSE2\_Sanyin | **0** | **0%** | **0** | **8,47 ms** | **11,9 ms** | **5,01 ms** | **6,81 ms** |
| ColorDiv\_Pas\_Sanyin | **0** | **0%** | **0** | 18,2 ms | 21,3 ms | 10,4 ms | 12,3 ms |
| ColorDiv\_Pas | 28.456 | 43,4% | 1 | 34,3 ms | 32,6 ms | 18,8 ms | 18,8 ms |

### ColorModulate

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorModulate\_SSE2 | 65.535 | 100% | 2 | **5,84 ms** | **6,92 ms** | 3,70 ms | **4,21 ms** |
| ColorModulate\_SSE2\_Sanyin | **0** | **0%** | **0** | 6,39 ms | 7,51 ms | **3,70 ms** | 4,28 ms |
| ColorModulate\_Pas\_Sanyin | **0** | **0%** | **0** | 13,4 ms | 15,1 ms | 7,68 ms | 8,53 ms |
| ColorModulate\_Pas | 44.364 | 67,7% | 1 | 21,5 ms | 20,7 ms | 12,1 ms | 11,7 ms |

### ColorMax

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorMax\_SSE2 | - | - | - | **4,92 ms** | **7,22 ms** | **3,26 ms** | **4,11 ms** |
| ColorMax\_Pas\_Sanyin | - | - | - | 10,3 ms | 10,6 ms | 6,03 ms | 6,06 ms |
| ColorMax\_Pas | - | - | - | 18,2 ms | 18,6 ms | 10,5 ms | 10,5 ms |

### ColorMin

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorMin\_SSE2 | - | - | - | **4,81 ms** | **7,24 ms** | **3,26 ms** | **4,14 ms** |
| ColorMin\_Pas\_Sanyin | - | - | - | 10,2 ms | 10,7 ms | 5,92 ms | 6,10 ms |
| ColorMin\_Pas | - | - | - | 14,3 ms | 15,9 ms | 9,28 ms | 9,65 ms |

### ColorDifference

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorDifference\_SSE2 | - | - | - | **5,59 ms** | **6,96 ms** | **3,70 ms** | **4,20 ms** |
| ColorDifference\_Pas\_Sanyin | - | - | - | 11,1 ms | 11,3 ms | 6,32 ms | 6,41 ms |
| ColorDifference\_Pas | - | - | - | 20,6 ms | 22,0 ms | 11,6 ms | 12,6 ms |

### ColorExclusion

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorExclusion\_SSE2 | - | - | - | **6,40 ms** | **7,99 ms** | **4,11 ms** | **4,65 ms** |
| ColorExclusion\_SSE2\_Sanyin | - | - | - | 6,41 ms | 9,15 ms | 4,13 ms | 5,13 ms |
| ColorExclusion\_Pas\_Sanyin | - | - | - | 17,6 ms | 18,6 ms | 10,1 ms | 10,6 ms |
| ColorExclusion\_Pas | - | - | - | 24,5 ms | 23,7 ms | 13,9 ms | 13,6 ms |

### ColorScreen

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorScreen\_SSE2\_Sanyin | - | - | - | **6,53 ms** | **8,02 ms** | **4,14 ms** | **4,70 ms** |
| ColorScreen\_Pas\_Sanyin | - | - | - | 13,8 ms | 15,7 ms | 8,05 ms | 8,93 ms |
| ColorScreen\_Pas | - | - | - | 24,6 ms | 26,9 ms | 14,0 ms | 15,3 ms |

### ColorDodge

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorDodge\_SSE2\_Sanyin | **0** | **0%** | **0** | **8,79 ms** | **12,8 ms** | **5,07 ms** | **7,19 ms** |
| ColorDodge\_Pas\_Sanyin | **0** | **0%** | **0** | 22,1 ms | 24,2 ms | 12,6 ms | 13,7 ms |
| ColorDodge\_Pas | 52.537 | 80,2% | 1 | 52,5 ms | 53,9 ms | 26,4 ms | 27,9 ms |

### ColorBurn

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| ColorBurn\_SSE2\_Sanyin | **0** | **0%** | **0** | **9,25 ms** | **12,8 ms** | **5,43 ms** | **7,28 ms** |
| ColorBurn\_Pas\_Sanyin | **0** | **0%** | **0** | 22,1 ms | 23,6 ms | 12,6 ms | 13,4 ms |
| ColorBurn\_Pas | 36.389 | 55,5% | 1 | 47,3 ms | 47,9 ms | 25,3 ms | 26,4 ms |

### BlendColorAdd

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendColorAdd\_SSE2\_Sanyin | - | - | - | **7,19 ms** | **9,36 ms** | **4,56 ms** | **5,28 ms** |
| BlendColorAdd\_Pas\_Sanyin | - | - | - | 15,3 ms | 16,9 ms | 8,64 ms | 9,57 ms |
| BlendColorAdd\_Pas | - | - | - | 27,3 ms | 27,6 ms | 15,5 ms | 15,7 ms |

### BlendColorModulate

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendColorModulate\_SSE2\_Sanyin | - | - | - | **7,98 ms** | **10,6 ms** | **4,57 ms** | **5,93 ms** |
| BlendColorModulate\_Pas\_Sanyin | - | - | - | 18,8 ms | 21,0 ms | 10,5 ms | 11,9 ms |
| BlendColorModulate\_Pas | - | - | - | 25,2 ms | 26,1 ms | 14,3 ms | 14,9 ms |

### BlendRegEx

| Function | Errors | Error % | Max error | 32-bit | 64-bit | Early exit<br>32-bit | Early exit<br>64-bit |
|---|---|---|---|---|---|---|---|
| BlendRegEx\_SSE41\_Sanyin\_2 | 2.946 | 0,6% | 1 | 7,93 ms | 9,46 ms | 4,55 ms | 5,40 ms |
| BlendRegEx\_SSE41\_Float\_Sanyin | **0** | **0%** | **0** | **7,51 ms** | 10,3 ms | **4,35 ms** | 6,03 ms |
| BlendRegEx\_SSE41\_Sanyin | 93.939 | 17,9% | 1 | 7,94 ms | 10,0 ms | 4,58 ms | 5,75 ms |
| BlendRegEx\_SSE2 | 170.861 | 32,6% | 2 | 8,71 ms | **9,34 ms** | 4,63 ms | **5,18 ms** |
| BlendRegEx\_SSE2\_Sanyin | 93.939 | 17,9% | 1 | 8,10 ms | 9,99 ms | 4,57 ms | 5,71 ms |
| BlendRegEx\_SSE2\_Sanyin\_2 | 2.946 | 0,6% | 1 | 8,81 ms | 10,4 ms | 5,02 ms | 5,92 ms |
| BlendRegEx\_ASM | 170.861 | 32,6% | 2 | 10,9 ms | 12,1 ms | 5,67 ms | 6,37 ms |
| BlendRegEx\_Pas\_Sanyin | **0** | **0%** | **0** | 18,1 ms | 17,4 ms | 9,74 ms | 9,29 ms |
| BlendRegEx\_Pas | 93.939 | 17,9% | 1 | 23,4 ms | 23,5 ms | 12,5 ms | 12,7 ms |

### BlendRegRGB

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| BlendRegRGB\_SSE2 | 1 | 50% | 1 | **7,19 ms** | **8,84 ms** |
| BlendRegRGB\_SSE41\_Sanyin | **0** | **0%** | **0** | 7,97 ms | 9,91 ms |
| BlendRegRGB\_SSE2\_Sanyin | **0** | **0%** | **0** | 8,31 ms | 10,2 ms |
| BlendRegRGB\_Pas\_Sanyin | **0** | **0%** | **0** | 17,3 ms | 17,6 ms |
| BlendRegRGB\_Pas | 56.526 | 86,3% | 1 | 27,6 ms | 27,6 ms |

### BlendMemRGB

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| BlendMemRGB\_SSE2 | 1 | 50% | 1 | **8,21 ms** | **9,55 ms** |
| BlendMemRGB\_SSE41\_Sanyin | **0** | **0%** | **0** | 9,06 ms | 10,5 ms |
| BlendMemRGB\_SSE2\_Sanyin | **0** | **0%** | **0** | 9,55 ms | 10,6 ms |
| BlendMemRGB\_Pas | 56.526 | 86,3% | 1 | 18,2 ms | 19,1 ms |
| BlendMemRGB\_Pas\_Sanyin | **0** | **0%** | **0** | 20,3 ms | 18,3 ms |

### CombineReg

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| CombineReg\_SSE2 | 39.339 | 30% | 1 | **7,40 ms** | **8,93 ms** |
| CombineReg\_ASM | 118.859 | 90,7% | 2 | 10,8 ms | 11,7 ms |
| CombineReg\_Pas\_Sanyin | **0** | **0%** | **0** | 12,0 ms | 13,1 ms |
| CombineReg\_Pas | 32.364 | 24,7% | 1 | 22,9 ms | 22,7 ms |

### CombineMem

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| CombineMem\_SSE41\_Kadaif | 16 | < 0,1% | 1 | **8,45 ms** | 10,1 ms |
| CombineMem\_SSE2\_Table | - | - | - | 9,27 ms | **9,77 ms** |
| CombineMem\_SSE2\_128 | 39.082 / 39.339 | 29,8% / 30% | 1 | 8,92 ms | 10,2 ms |
| CombineMem\_SSE41\_8081 | - | - | - | 9,26 ms | 11,2 ms |
| CombineMem\_ASM | 118.859 | 90,7% | 2 | 11,3 ms | 12,4 ms |
| CombineMem\_Pas\_Retro | 120.793 | 92,1% | 1 | 13,7 ms | 13,1 ms |
| CombineMem\_Pas\_Sanyin | **0** | **0%** | **0** | 13,7 ms | 13,5 ms |
| CombineMem\_Pas\_Div255 | - | - | - | 23,7 ms | 20,6 ms |
| CombineMem\_Pas\_Table | - | - | - | 23,9 ms | 23,3 ms |

### ScaleMems

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| ScaleMems\_SSE2\_Sanyin | - | - | - | **3,97 ms** | **2,82 ms** |
| ScaleMems\_SSE41 | - | - | - | 8,86 ms | 8,84 ms |
| ScaleMems\_Pas | - | - | - | 21,6 ms | 21,7 ms |

### ColorScale

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| ColorScale\_SSE2 | 65.280 | 99,6% | 2 | **4,07 ms** | **4,98 ms** |
| ColorScale\_SSE2\_Sanyin | **0** | **0%** | **0** | 4,82 ms | 5,28 ms |
| ColorScale\_Pas\_Sanyin | **0** | **0%** | **0** | 7,15 ms | 7,82 ms |
| ColorScale\_Pas | 247.266 | 93,7% | 2 | 10,4 ms | 10,4 ms |

### LightenReg

| Function | Errors | Error % | Max error | 32-bit | 64-bit |
|---|---|---|---|---|---|
| LightenReg\_SSE2 | **0** | **0%** | **0** | **4,78 ms** | **4,32 ms** |
| LightenReg\_SSE2\_Sanyin | **0** | **0%** | **0** | 4,81 ms | 5,02 ms |
| LightenReg\_Pas\_Sanyin | **0** | **0%** | **0** | 9,49 ms | 8,84 ms |
| LightenReg\_Pas | **0** | **0%** | **0** | 20,9 ms | 20,5 ms |
