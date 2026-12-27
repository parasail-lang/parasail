with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;
procedure Out_Parameters is
   package Q is
      type R is tagged record Lo, Hi : Integer := 0; end record;
      procedure Set (X : in out R; L, H : Integer);
      subtype P is R with Dynamic_Predicate => P.Lo < P.Hi;
   end Q;
   package body Q is
      procedure Set (X : in out R; L, H : Integer) is begin X.Lo := L; X.Hi := H; end Set;
   end Q;
   use Q;
   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   type Arr is array (1 .. 3) of Even;
   type Mat is array (Boolean, Character range 'a' .. 'c') of Positive;
   subtype Up is Arr with Dynamic_Predicate => Up (1) < Up (3);
   procedure Put (X : out Integer; V : Integer) is begin X := V; end Put;
   procedure Move (X : in out Integer; I : in out Integer) is begin X := X + 2; I := I + 1; end Move;
   procedure Swap (A : in out Arr) is T : constant Integer := A (1); begin A (1) := A (3); A (3) := T; end Swap;
   procedure Try (N : Integer) is
      X : P := (1, 2); E : Even := 2; A : Up := (2, 4, 6); I : Integer := 1; M : Mat := (others => (others => 1));
      type Rec is record F : Even := 4; G : Up := (2, 4, 6); H : P := (3, 4); end record; W : Rec;
      procedure Msg (T : String) is begin Put_Line (N'Image & " " & T); end Msg;
   begin
      case N is
         when 1 => X.Set (3, 4); Msg ("ok" & X.Lo'Image); X.Set (4, 3); Msg ("bad");
         when 2 => Set (X, 3, 4); Msg ("ok" & X.Lo'Image); Set (X, 4, 3); Msg ("bad");
         when 3 => Put (E, 8); Msg ("ok" & E'Image); Put (E, 9); Msg ("bad");
         when 4 => Swap (A); Msg ("bad");
         when 5 => Move (A (I), I); Msg ("ok" & A (1)'Image & A (2)'Image & I'Image); Put (A (I + 1), 3); Msg ("bad");
         when 6 => Put (W.F, 5); Msg ("bad");
         when 7 => W.H.Set (1, 9); Msg ("ok" & W.H.Hi'Image); Set (W.H, 9, 1); Msg ("bad");
         when 8 => Swap (W.G); Msg ("bad");
         when 9 => Put (M (I = 1, 'b'), 7); Msg ("ok" & M (True, 'b')'Image); Put (M (False, 'c'), 0); Msg ("bad");
         when others => null;
      end case;
   exception
      when Assertion_Error => Msg ("Assertion_Error");
      when Constraint_Error => Msg ("Constraint_Error");
   end Try;
begin
   for N in 1 .. 9 loop Try (N); end loop;
end Out_Parameters;
