with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
--  When the objects of a declare expression are finalized, and where their
--  storage is
procedure Lifetimes is
   package P is
      type T is new Ada.Finalization.Controlled with record
         N : Integer := 0;
      end record;
      overriding procedure Adjust (X : in out T);
      overriding procedure Finalize (X : in out T);
      function Make (N : Integer) return T;
      function Val (X : T) return Integer is (X.N);
      function Sum (A : Integer; X, Y : T; B : Integer) return Integer is
        (A + X.N * 10 + Y.N * 100 + B * 1000);
      Live : Integer := 0;
   end P;
   package body P is
      procedure Adjust (X : in out T) is
      begin
         if X.N /= 0 then
            Live := Live + 1;
         end if;
      end Adjust;
      procedure Finalize (X : in out T) is
      begin
         if X.N /= 0 then
            Live := Live - 1;
            X.N := 0;
         end if;
      end Finalize;
      function Make (N : Integer) return T is
      begin
         Live := Live + 1;
         return (Ada.Finalization.Controlled with N => N);
      end Make;
   end P;
   use P;

   procedure Show (What : String; N : Integer) is
   begin
      Put_Line (What & N'Image & " live" & Live'Image);
   end Show;

   function Ret (N : Integer) return Integer is
     (declare X : constant T := Make (N); Y : constant T := X; begin Val (X) + Val (Y));
   function Ret_T (N : Integer) return T is
     (declare X : constant T := Make (N); begin X);
   function Ret_New (N : Integer) return T is
     (declare X : constant T := Make (N); begin Make (Val (X) + 1));

   N : Integer;
   V : T;
   type Pair is record L, R : T; end record;
   W : Pair;
   type List is array (1 .. 3) of T;
   A : List;
begin
   N := Sum (1, Make (2), (declare X : constant T := Make (3); begin X), 4);
   Show ("operand", N);
   N := Sum ((declare X : constant T := Make (1); begin Val (X)),
             (declare X : constant T := Make (2); begin X),
             (declare X : constant T := Make (4); Y : T renames X; begin Y),
             (declare X : constant T := Make (5); begin Val (X) + Val (X)));
   Show ("operands", N);
   Show ("function", Ret (7));
   V := Ret_T (8);
   Show ("function", V.N);
   V := Ret_New (Val (Ret_T (9)));
   Show ("nested", V.N);
   V := (if N > 0 then (declare X : constant T := Make (6); begin X) else V);
   Show ("if", V.N);
   W := (L => (declare X : constant T := Make (3); begin X),
         R => (declare X : T renames V; begin X));
   Show ("record", W.L.N * 10 + W.R.N);
   A := (for I in 1 .. 3 => (declare X : constant T := Make (I); begin X));
   Show ("array", A (1).N * 100 + A (2).N * 10 + A (3).N);
   Show ("for some", Boolean'Pos
     (for some I in 1 .. 5 => (declare X : constant T := Make (I); begin Val (X) = 4)));
   while (declare X : constant T := Make (N); begin Val (X) > 0) loop
      N := N / 100;
   end loop;
   Show ("while", N);
   if (declare X : constant T := Make (3); Y : constant T := Make (4); begin Val (X) + Val (Y) = 7) then
      Show ("condition", 1);
   end if;
   for I in 1 .. (declare X : constant T := Make (2); begin Val (X)) loop
      Show ("bound", I);
   end loop;
   declare
      B : constant T := (declare X : constant T := Make (3); begin X);
      C : T renames Make (4);
      D : constant Integer := (declare Y : constant T := B; begin Val (Y));
   begin
      Show ("block", Val (B) + Val (C) + D);
   end;
   begin
      N := (declare X : constant T := Make (3); Y : constant T := Make (Integer'Last); begin Val (X) + Val (Y));
      Show ("no exception", N);
   exception
      when Constraint_Error => Put_Line ("overflow");
   end;
   V := Make (0);
   W := (V, V);
   A := (others => V);
   Show ("end", 0);
end Lifetimes;
