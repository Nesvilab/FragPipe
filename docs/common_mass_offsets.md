# Common mass offsets (Mass-Offset-CommonPTMs workflow)

The 86 mass offsets searched by the **Mass-Offset-CommonPTMs** workflow in FragPipe are listed below, each with the sites it is allowed on and, for the labile modifications, its diagnostic and remainder ions. The modification names follow the [Unimod](https://www.unimod.org/modifications_list.php) annotations. Unmodified peptides (the zero offset) are also searched.

All of them except the intra-peptide disulfide (-116.0586) can be added to any mass offset search with the **Add common offset(s)...** menu of the MSFragger mass offsets editor, which enters the offset with its sites and ions. See the [mass offset tutorial](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#adding-many-offsets-at-once) for how to edit mass offsets.

**NOTES:**
* The workflow searches with carbamidomethylation of C as a fixed modification and with **Adjust offset masses for fixed modifications** unchecked, so the masses of the offsets on C are shifts from carbamidomethyl C (for example, -91.0092 on C is dehydroalanine, and 0.984 on C is carboxymethyl C). When an offset on C is added with **Add common offset(s)...** to a search that adjusts for fixed modifications, it is entered as the full modification of unmodified C, so it is searched the same way.
* Methionine oxidation is searched as a variable modification in this workflow, so it is not in the list.
* The sites are written as in the mass offsets editor: `[^` is a protein N-terminus, `]^` a protein C-terminus, `n^` a peptide N-terminus, `c^` a peptide C-terminus, and a residue after `n` or `c` is that residue at a peptide terminus (e.g., `nQ`, `cE`). See [Sites](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#sites).

Mass shift (Da) | Modification | Sites | Diagnostic ions (m/z) | Peptide remainders (Da) | Fragment remainders (Da)
--: | --- | --- | --- | --- | ---
-116.0586 | Disulfide within the peptide (C) | `C` |  |  | 
-91.0092 | Dehydroalanine (C) | `C` |  |  | 
-58.0293 | Disulfide / dehydro (C) | `C` |  |  | 
-45.0215 | Thiazolidine / formaldehyde +12 (C) | `C` |  |  | 
-43.0058 | Methylation (C) | `C` |  |  | 
-41.0265 | Oxidation (C) | `C` |  |  | 
-32.0085 | Met to aspartic semialdehyde (M) | `M` |  |  | 
-30.0106 | Decarboxylation (DE) / pyrrolidinone (P) | `PDE` |  |  | 
-28.0313 | Nitrosylation (C) | `C` |  |  | 
-25.0494 | Persulfide (C) | `C` |  |  | 
-25.0316 | Dioxidation (C) | `C` |  |  | 
-18.0106 | Water loss (C-term E, DYTS) | `cEDYTS` |  |  | 
-17.0265 | Ammonia loss (N-term Q/C, QTS) | `nQnCQTS` |  |  | 
-15.0109 | Acetylation (C) | `C` |  |  | 
-14.0157 | Carbamylation (C) | `C` |  |  | 
-9.0367 | Trioxidation (C) | `C` |  |  | 
-2.0157 | Didehydro (SYT) / dehydromethionine (N-term M) | `SYTnM` |  |  | 
-0.984 | Amidation (protein C-term) | `]^` |  |  | 
0.984 | Deamidation (NQ) / carboxymethyl (C) | `NQC` |  |  | 
3.9949 | Kynurenine (W) | `W` |  |  | 
12 | Formaldehyde +12 (protein N-term, KRHYWF) | `[^KRHYWF` |  |  | 
13.0204 | Crotonaldehyde (C) | `C` |  |  | 
13.9793 | Carbonylation (PWSRQLIEAV) | `PWSRQLIEAV` |  |  | 
14.0157 | Methylation (protein N-term, CEDLIRQNKHST) | `[^CEDLIRQNKHST` |  |  | 
15.9949 | Oxidation (TESQLIWHVRYFPNKD) | `TESQLIWHVRYFPNKD` |  |  | 
19.9898 | Hydroxykynurenine (W) | `W` |  |  | 
21.9694 | Cation: Mg(II) (DE, C-term) | `DEc^` |  |  | 
21.9819 | Cation: Na (DE, C-term) | `DEc^` |  |  | 
22.9354 | Sulfation (C) | `C` |  |  | 
22.9449 | Phosphorylation (C) | `C` |  |  | 
23.9581 | Cation: Al(III) (DE, C-term) | `DEc^` |  |  | 
26.0157 | Acetaldehyde +26 (KH) | `KH` |  |  | 
27.9949 | Formylation (N-term, TKS) | `n^TKS` |  |  | 
28.0313 | Dimethylation (protein N-term, NKRHED) | `[^NKRHED` |  |  | 
28.9789 | Malonylation (C) | `C` |  |  | 
28.9902 | Nitrosylation (Y) | `Y` |  |  | 
29.9742 | Quinone (WY) | `WY` |  |  | 
30.0106 | Hydroxymethyl (NKWY) | `NKWY` |  |  | 
31.9721 | Sulfide (DW) / carbamidomethyl persulfide (C) | `DWC` |  |  | 
31.9898 | Dioxidation (WYFMKRPEILV) | `WYFMKRPEILV` |  |  | 
37.9469 | Cation: Ca(II) (ED, C-term) | `EDc^` |  |  | 
37.9559 | Cation: K (ED, C-term) | `EDc^` |  |  | 
42.0106 | Acetylation (protein N-term, TSKYHR) | `[^TSKYHR` |  |  | 
42.047 | Trimethylation / propyl (RKDE) | `RKDE` |  |  | 
43.0058 | Carbamylation (N-term, YTSMRK) | `n^YTSMRK` |  |  | 
43.9898 | Carboxylation (EDKW) | `EDKW` |  |  | 
44.9851 | Nitration (YWF) | `YWF` |  |  | 
47.9847 | Trioxidation (YW) | `YW` |  |  | 
52.9115 | Cation: Fe(III) (DE, C-term) | `DEc^` |  |  | 
53.9193 | Cation: Fe(II) (DE, C-term) | `DEc^` |  |  | 
54.0106 | Methylglyoxal hydroimidazolone, MG-H1 (R) | `R` |  |  | 
55.9197 | Cation: Ni(II) (DE, C-term) | `DEc^` |  |  | 
57.0215 | Carbamidomethylation (N-term, YTSEDHKMC) | `n^YTSEDHKMC` |  |  | 
61.9135 | Cation: Zn(II) (EDH) | `EDH` |  |  | 
61.9218 | Cation: Cu(I) (EDH) | `EDH` |  |  | 
61.9826 | Cysteinylation (C) | `C` |  |  | 
68.0262 | Crotonylation (K) | `K` |  |  | 
70.0419 | Butyrylation / crotonaldehyde (KH) | `KH` |  |  | 
71.0371 | Propionamide (K) | `K` |  |  | 
79.9568 | Sulfation (STY) | `STY` |  |  | 0
79.9663 | Phosphorylation (ST) | `ST` |  |  | -18.01056, 79.9663
79.9663 | Phosphorylation (Y) | `Y` | 216.04257 |  | 79.9663
86.0004 | Malonylation (SK) | `SK` |  |  | 
100.016 | Succinylation (K, protein N-term) | `[^K` |  |  | 
105.0314 | Hexose (C) | `C` |  |  | 
114.0429 | GlyGly / dicarbamidomethyl (TSKHR) | `TSKHR` |  |  | 
146.05791 | dHex (NTS) | `NTS` |  |  | 0
147.16631 | Farnesylation (C) | `C` |  |  | 
153.1769 | Myristoylation (C) | `C` |  |  | 
162.0528 | Hexose (WTSNRKY) | `WTSNRKY` | 163.06009, 145.04953 |  | 0
176.0321 | Glucuronyl (ST) | `ST` |  |  | 
178.0477 | Galactosyl (K) | `K` |  |  | 
181.20821 | Palmitoylation (C) | `C` |  |  | 
183.0354 | AEBS (YSKH) | `YSKH` |  |  | 
203.07941 | HexNAc (TSN) | `TSN` | 204.08664, 168.06552, 144.0656, 138.05499 | 203.07938 | 0
210.19839 | Myristoylation (K) | `K` |  |  | 
228.11099 | Bacillosamine (N) | `N` |  |  | 
229.01401 | Pyridoxal phosphate (K) | `K` |  |  | 
238.22971 | Palmitoylation (TSK) | `TSK` |  |  | 
301.98651 | Unknown +302 (DE) | `DE` |  |  | 
340.10059 | Glucosylgalactosyl (K) | `K` |  |  | 
349.1373 | HexNAc(1)dHex(1) (TSN) | `TSN` | 350.14456 | 203.07938, 349.13727 | 0
365.1322 | Hex(1)HexNAc(1) (NTS) | `NTS` | 204.08664, 168.06552, 366.13947, 144.0656, 138.05499 | 203.07938, 365.1322 | 0
406.15869 | HexNAc(2) (TSN) | `TSN` | 204.08664, 168.06552, 144.0656, 138.05499 | 203.07938, 406.15875 | 0
484.03961 | ADP-ribosylation (C) | `C` | 136.06232, 250.09401, 348.07037, 428.03668 | -57.02146, 57.01023, 136.97656, 234.95345, 348.98516 | -57.02146
541.0611 | ADP-ribosylation (DKETSNRH) | `DKETSNRH` | 136.06232, 250.09401, 348.07037, 428.03668 | 0, 114.03169, 193.99802, 291.97491, 406.00662 | 0
