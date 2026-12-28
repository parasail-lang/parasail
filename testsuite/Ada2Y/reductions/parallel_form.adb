with Ada.Text_IO; use Ada.Text_IO;
procedure Parallel_Form is
   --  Parallel reductions as operands of other calls, of several types, and
   --  with exceptions
   type Span is record
      First, Last : Integer;
   end record;
   function "&" (L, R : Span) return Span is (L.First, R.Last)
     with Nonblocking;
   function To_Span (I : Integer) return Span is (I, I) with Nonblocking;
   procedure Show (S : Span) is
   begin Put_Line (S.First'Image & S.Last'Image); end Show;

   generic
      type Element is private;
      with function Join (L, R : Element) return Element with Nonblocking;
      with function Make (I : Integer) return Element with Nonblocking;
   function Joined (N : Integer) return Element;
   function Joined (N : Integer) return Element is
     ([parallel (3) for I in 1 .. N => Make (I)]'Reduce (Join, Make (0)));

   My_Error : exception;
   function Fail (L, R : Integer) return Integer is
     (if L = 7 or R = 7 then raise My_Error else L + R) with Nonblocking;

   A : array (1 .. 10) of Integer := (others => 1);
   function F (N : Integer) return Integer with Nonblocking;
   function F (N : Integer) return Integer is begin return N; end F;
   function G (X, Y : Integer) return Integer with Nonblocking;
   function G (X, Y : Integer) return Integer is begin return X * 100 + Y; end G;
   procedure Show (X, Y, Z : Integer) is
   begin Put_Line (X'Image & Y'Image & Z'Image); end Show;
   function Sum_To is new Joined (Integer, "+", F);
   function Span_To is new Joined (Span, "&", To_Span);
begin
   Show (F (A'Parallel_Reduce ("+", 0)), F (2), F (3));
   Show (F (1), F (A'Parallel_Reduce ("+", 0)), F (3));
   Show (A'Parallel_Reduce ("+", 0), F (2) + F (3), A'Parallel_Reduce ("+", 5));
   Show (F (2) + F (3), A'Parallel_Reduce ("+", 0), F (4) + F (5));
   Show (G (F (1), F (2)), G (F (3), A'Parallel_Reduce ("+", F (1) + F (2))),
         G (A'Parallel_Reduce ("+", 0), F (4)));
   Show ([parallel for I in 1 .. F (6) => F (I) + F (I)]'Reduce ("+", 0),
         F ([parallel for I in 1 .. 6 => G (F (I), F (I))]'Reduce ("+", F (0))),
         F ((declare X : constant Integer := F (1) + F (2); begin X)));
   Show ([parallel for I in 1 .. 3 =>
           F ([parallel for J in 1 .. 3 => F (I) * F (J)]'Reduce ("+", 0))]'Reduce ("+", 0), 
         1, F (2));
   for K in 1 .. 200 loop
      if G (F (3), A'Parallel_Reduce ("+", F (1) + F (2))) /= 313 
        or G (A'Parallel_Reduce ("+", 0), F (F (4) + F (1))) /= 1005 then Put ("X"); end if;
   end loop;
   Put_Line (Integer'Image ([parallel for I in 1 .. 9 => I]'Reduce ("+", 0)));
   Show ([parallel for I in 1 .. 9 when I > 5 => To_Span (I)]'Reduce
     ("&", To_Span (4)));
   Put_Line (Sum_To (5)'Image);
   Show (Span_To (5));
   Put_Line (Integer'Image ([for X of A => X]'Reduce ("+", 1 + 2)));
   declare
      V : Integer;
   begin
      V := [parallel (0) for I in 1 .. 9 => I]'Reduce ("+", 0);
      Put_Line ("No exception" & V'Image);
   exception
      when Program_Error => Put_Line ("No chunks");
   end;
   declare
      V : Integer;
   begin
      V := [parallel for I in 1 .. 9 => I]'Reduce (Fail, 0);
      Put_Line ("No exception" & V'Image);
   exception
      when My_Error => Put_Line ("My_Error");
   end;
end Parallel_Form;
