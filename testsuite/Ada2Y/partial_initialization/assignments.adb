with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
--  Slices, allocators and nested aggregates.  Live is the number of objects
--  that are to be finalized later.
procedure Assignments is
   Oops : exception;
   package Parts is
      Bad : Integer := 0;
      Live : Integer := 0;
      type Part is new Ada.Finalization.Controlled with record
         N : Natural := 0;
      end record;
      overriding procedure Adjust (P : in out Part);
      overriding procedure Finalize (P : in out Part);
      function Make (N : Natural) return Part;
      type List is array (Positive range <>) of Part;
      type Three is record A, B, C : Part; end record;
      type Any is access Part'Class;
      type Ptr is access Three;
      type Lists is array (Positive range <>) of List (1 .. 2);
      type Recs is array (Positive range <>) of Three;
   end Parts;
   package body Parts is
      procedure Adjust (P : in out Part) is
      begin if P.N > 0 then Live := Live + 1; end if; end Adjust;
      procedure Finalize (P : in out Part) is
      begin if P.N > 0 then Live := Live - 1; end if; end Finalize;
      function Make (N : Natural) return Part is
      begin
         if N = Bad then raise Oops; end if;
         Live := Live + 1;
         return (Ada.Finalization.Controlled with N => N);
      end Make;
   end Parts;
   use Parts;
   procedure Show (S : String) is
   begin Put_Line (S & Live'Image); end Show;
begin
   declare
      A : List := (Make (1), Make (2), Make (3), Make (4));
      B : List := (Make (5), Make (6));
      I : Integer := 3;
   begin
      A (1 .. 2) := B;
      Show ("slice" & A (1).N'Image);
      A (2 .. 3) := (Make (7), Make (8));
      Show ("slice" & A (3).N'Image);
      A (2 .. 3) := A (1 .. 2);
      Show ("overlap" & A (3).N'Image);
      begin
         A (I .. I + 2) := (Make (1), Make (2), Make (3));
      exception when Constraint_Error => Show ("bad slice");
      end;
      begin
         A (I .. I + 1) := (1 .. I => Make (9));
      exception when Constraint_Error => Show ("bad length");
      end;
      Bad := 2;
      begin
         A (I .. I + 1) := (Make (1), Make (2));
      exception when Oops => Show ("oops");
      end;
   end;
   Show ("end");
   Bad := 3;
   declare
      P : Ptr; Q : Any;
   begin
      begin P := new Three'(Make (1), Make (2), Make (3));
      exception when Oops => Show ("allocator"); end;
      begin P := new Three'(Make (1), Make (2), Make (4)); Show ("allocated");
      end;
      begin Q := new Part'(Make (3));
      exception when Oops => Show ("class"); end;
      P.all := (Make (5), Make (6), Make (7));
      Show ("assigned");
      begin P.all := (Make (5), Make (6), Make (3));
      exception when Oops => Show ("not assigned"); end;
   end;
   Live := 0;
   declare
      L : Lists := (1 => (Make (1), Make (2)), 2 => (others => Make (4)));
      R : Recs := (1 .. 3 => (Make (1), Make (2), Make (4)));
   begin
      Show ("nested");
      begin
         L := (1 => (Make (1), Make (2)), 2 => (Make (4), Make (3)));
      exception when Oops => Show ("not assigned"); end;
      for Last in 1 .. 4 loop
         begin
            R := (for J in 1 .. 3 =>
                    (Make (1), Make (2), Make (if J = Last then 3 else 4)));
            Show ("assigned");
         exception when Oops => Show ("not assigned"); end;
      end loop;
      begin
         R := R (1 .. 1) & R (3) & Recs'(1 => (Make (1), Make (3), Make (1)));
      exception when Oops => Show ("not assigned"); end;
      R := R (2 .. 3) & Three'(Make (1), Make (2), Make (1));
      Show ("assigned");
   end;
   Show ("end");
end Assignments;
