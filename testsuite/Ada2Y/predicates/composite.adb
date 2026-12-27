with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;
procedure Composite is
   type Arr is array (Positive range <>) of Integer;
   function Sorted (A : Arr) return Boolean is
     (for all I in A'First .. A'Last - 1 => A (I) <= A (I + 1));
   subtype S is Arr with Dynamic_Predicate => Sorted (S);
   subtype S3 is S (1 .. 3);
   type Fixed is array (1 .. 2) of Integer with Dynamic_Predicate => Fixed (1) < Fixed (2);
   type R is record Lo, Hi : Integer := 0; end record;
   subtype RP is R with Dynamic_Predicate => RP.Lo < RP.Hi;
   type RQ is record Lo : Integer := 0; Hi : Integer := 0; end record with Dynamic_Predicate => RQ.Lo < RQ.Hi;
   type NoDef is record Lo, Hi : Integer; end record with Dynamic_Predicate => NoDef.Lo < NoDef.Hi;
   procedure Try (N : Integer) is
      procedure Msg (T : String) is begin Put_Line (N'Image & " " & T); end Msg;
      A : Arr := (3, 2, 1);
      B : Arr := (1, 2, 3);
      F : Fixed := (1, 2);
      P : RP := (1, 2);
   begin
      case N is
         when 1 => declare X : S := A; begin Msg ("bad" & X (1)'Image); end;
         when 2 => declare X : S3 := B; begin Msg ("ok" & X (1)'Image); X (1) := 9; Msg ("ok, comp"); X := A; Msg ("bad"); end;
         when 3 => A := S (B); Msg ("ok"); A := S (Arr'(5, 4, 3)); Msg ("bad");
         when 4 => A := S'(1, 2, 3); Msg ("ok"); A := S'(3, 1, 3); Msg ("bad");
         when 5 => F := (3, 4); Msg ("ok"); F := (4, 3); Msg ("bad");
         when 6 => F := Fixed'(4, 3); Msg ("bad");
         when 7 => P := RP'(3, 4); Msg ("ok"); P := RP'(4, 3); Msg ("bad");
         when 8 => P := RP'(Lo => 3, Hi => 3); Msg ("bad");
         when 9 => declare X : RP; begin Msg ("bad" & X.Lo'Image); end;
         when 10 => declare X : RQ; begin Msg ("bad" & X.Lo'Image); end;
         when 11 => declare X : NoDef; begin X.Lo := 1; Msg ("ok" & X.Lo'Image); end;
         when 12 => declare type Q is access RQ; X : Q := new RQ; begin Msg ("bad" & X.Lo'Image); end;
         when 13 => declare X : S3; begin X (1) := 1; Msg ("ok" & X (1)'Image); end;
         when 14 => declare type W is record C : RQ; end record; X : W; begin Msg ("bad" & X.C.Lo'Image); end;
         when 15 => declare type W is array (1 .. 2) of RQ; X : W; begin Msg ("bad" & X (1).Lo'Image); end;
         when 16 => A := S3 (B); Msg ("ok"); A := S3 (A (1 .. 3) & (1 .. 0 => 1)); Msg ("ok"); A := S3 (Arr'(1, 1, 0)); Msg ("bad");
         when 17 => Msg (Boolean'Image (A in S) & Boolean'Image (B in S) & Boolean'Image (B in S3) & Boolean'Image (P in RP));
         when others => Msg ("none");
      end case;
   exception
      when Assertion_Error => Msg ("Assertion_Error");
      when Constraint_Error => Msg ("Constraint_Error");
   end Try;
begin
   for I in 1 .. 17 loop Try (I); end loop;
end Composite;
