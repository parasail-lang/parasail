with Counters; use Counters;
--  Mistakes with the attribute Access of protected operations, and prefixes
--  that are not supported yet
procedure Errors is
   type Plain is access procedure (By : Integer);
   type Change is access protected procedure (By : Integer);
   type Counter_Ptr is access Counter;

   protected Gate is
      entry Pass (N : Integer);
      procedure Open;
   end Gate;

   protected body Gate is
      entry Pass (N : Integer) when True is
      begin
         null;
      end Pass;

      procedure Open is null;
   end Gate;

   Ptr : Counter_Ptr := new Counter (1);

   A : Plain := Total.Add'Access;                 --  Not a protected type
   C : Change := Gate.Pass'Access;                --  An entry
   D : Change := Gate.Open'Access;                --  Wrong profile
   E : Change := Ptr.Add'Access;                  --  Not supported yet

   C10 : Counter (10);

   procedure Nested is
      F : Change := C10.Add'Access;               --  Not supported yet
   begin
      F (1);
   end Nested;
begin
   null;
end Errors;
