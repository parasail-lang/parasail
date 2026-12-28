package body Counters is
   procedure Add (C : in out Counter; By : Integer) is
   begin
      C.Value := C.Value + By;
   end Add;

   function Total (C : Counter; Factor : Integer := 1) return Integer is
     (C.Value);
end Counters;
