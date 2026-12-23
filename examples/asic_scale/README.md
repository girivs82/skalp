# Designs for the ASIC flow at scale

Chains of single-precision floating-point multiply-accumulate units, to
see how `skalp build` on a PDK behaves as a design grows. Each unit adds
its product to the result of the one before; every input is registered.

| file | units | cells on sky130 (`--optimize quick`) |
|---|---|---|
| `fp_mac_chain_1.sk` | 1 | about 8,000 |
| `fp_mac_chain_4.sk` | 4 | about 33,000 |
| `fp_mac_chain_16.sk` | 16 | about 131,000 |

The logic between two registers is a multiplier and an adder, about
48 ns on sky130 at the typical corner, so 20 MHz is a rate the design
meets there.
