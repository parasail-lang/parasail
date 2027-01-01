# The conventions C_Variadic_n (RM B.3)

Status: done 2027-01-01. The objectives and test are in `ACATS_2Y/Tests_RM_B_3`: BXB3050. In Ada2Y: `variadic_errors`.

* `Check_Variadic` in `ada_strict.y` checks that the aspect `Convention => C_Variadic_n` is given for a subprogram or access-to-subprogram type with at least n parameters, and that n is a number.
* In a subprogram with the aspect `Import`, the convention means the same as C. The aspect `Import` itself is not supported, so a variadic function of C cannot be called yet.
* Not checked: the convention in `pragma Convention`, which is ignored, and whether the types of the parameters are C-compatible.
* The names of other conventions that are not known are still accepted without a message.
