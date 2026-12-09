# mitofreq 0.0.3

* Fixed which SNVs are excluded in `d_helix_refined_long` and `d_gnomAD_refined_long`:
  * A variant seen only once (globally) now only excludes that variant, not all variants at the position.
  * Indels are set aside before checking for more than one reference. Previously, an indel record (e.g., 73 ATG > A) excluded all SNVs at the position.
  * Positions with at least one SNV: HelixMTdb 7,734 (was 6,623), gnomAD 6,439 (was 5,570).
* Fixed `N_TLHG` in `d_gnomAD_refined_long`. At positions with more than one variant record it was the sum over the records. This made variants too rare and the reference base too common. A variant now has the `hap_AN` of its own record.
* `extend_profile()` no longer uses the frequency of the reference base for a variant that is not in the data for the TLHG. Such variants are ignored.
* `ExcludeReason` has the new value "Not a single base variant", and `d_gnomAD` now records "Variant only seen once".

# mitofreq 0.0.2

* Initial release