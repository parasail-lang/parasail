--  Used by inherited_expressions.adb
package Counters is
   Limit : constant Integer := 100;

   type Trace is (Quiet, Verbose);
   Level : Trace := Quiet;

   type Counter is tagged record
      Value : Integer := 0;
   end record;

   function Weight (C : Counter) return Integer is (1);
   function Zero return Counter is (Value => 0);

   --  Not a primitive operation
   function Is_Small (N : Integer) return Boolean is (N < Limit);

   procedure Add (C : in out Counter; By : Integer)
     with Pre'Class  => Is_Small (By) and then Level = Quiet
                          and then By * C.Weight < 50,
          Post'Class => C.Value = C.Value'Old + By * Weight (C)
                          and then (for all I in 1 .. 3 => I * By /= 21);

   function Total (C : Counter; Factor : Integer := 1) return Integer
     with Post'Class => Total'Result >= Factor * Weight (C);
end Counters;
