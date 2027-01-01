with Ada.Text_IO; use Ada.Text_IO;
--  The prefix of the attribute Range is evaluated once in the declaration of
--  a subtype, type or object.
procedure Declared_Ranges is
   type Vec is array (Integer range <>) of Integer;
   type Mat is array (Integer range <>, Integer range <>) of Integer;
   Calls : Integer := 0;
   function F (N : Integer) return Vec is
   begin
      Calls := Calls + 1;
      return V : Vec (1 .. N) := (others => 0);
   end F;
   function G (N : Integer) return Mat is
   begin
      Calls := Calls + 1;
      return V : Mat (1 .. N, 2 .. N) := (others => (others => 0));
   end G;
   procedure Show (S : String; L : Integer) is
   begin
      Put_Line (S & L'Image & " calls" & Calls'Image); Calls := 0;
   end Show;
   type E is (A, B, C);
   type EV is array (E range <>) of Integer;
   function H return EV is
   begin
      Calls := Calls + 1; return (A .. B => 1);
   end H;
begin
   declare subtype S is Integer range F (3)'Range; begin Show ("subtype", S'Last); end;
   declare X : Vec (F (4)'Range); begin X := (others => 1); Show ("object", X'Last); end;
   declare X : array (F (5)'Range) of Integer; begin Show ("anonymous", X'Last); end;
   declare subtype S is Vec (F (6)'Range); begin Show ("array subtype", S'Last); end;
   declare X : Mat (1 .. 2, G (3)'Range (2)); begin Show ("matrix", X'Last (2)); end;
   declare type T is new Integer range F (3)'Range; begin Show ("type", Integer (T'Last)); end;
   declare X : Integer range F (3)'Range := 2; begin Show ("constraint", X); end;
   declare subtype S is E range H'Range; begin Show ("enum", S'Pos (S'Last)); end;
   declare type T is array (F (3)'Range, G (4)'Range (2)) of Integer; begin Show ("array type", T'Last (2)); end;
   declare type P is access Vec; X : P := new Vec (F (3)'Range); begin Show ("allocator", X'Last); end;
   declare type Rec is record V : Vec (F (3)'Range); end record; X : Rec; begin Show ("component", X.V'Last); end;
end Declared_Ranges;
