--  The tested expression of a membership test is evaluated once, and its
--  objects are finalized
with Ada.Text_IO; use Ada.Text_IO;
with Tickets; use Tickets; use Tickets.Office;
procedure Memberships is
   subtype Small is Integer range 1 .. 10;
   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   subtype Prime is Small with Static_Predicate => Prime in 2 | 3 | 5 | 7;
   subtype Word is String (1 .. 3);
   subtype Short_Label is Label (2);
   type Colour is (Red, Green, Blue);
   type Light is (Red, Yellow, Green);
   type Access_Integer is access Integer;
   subtype Some_Access is not null Access_Integer;

   Calls : Natural := 0;

   function Next return Integer is
   begin
      Calls := Calls + 1;
      Put_Line ("  call" & Calls'Image);
      return Calls;
   end Next;

   function Pick return Colour is
   begin
      Put_Line ("  colour");
      return Green;
   end Pick;

   function Pick return Light is
   begin
      Put_Line ("  light");
      return Green;
   end Pick;

   function Real return Float is
   begin
      Put_Line ("  real");
      return 2.5;
   end Real;

   function Text (N : Natural) return String is
   begin
      Put_Line ("  text");
      return (1 .. N => 'a');
   end Text;

   function Allocated return Access_Integer is
   begin
      Put_Line ("  access");
      return new Integer'(1);
   end Allocated;

   procedure Test (Name : String; Result : Boolean) is
   begin
      Show (Name & (if Result then " yes" else " no"), 0);
   end Test;

   type Numbers is array (1 .. 3) of Integer;
   A : Numbers := (4, 5, 6);
   Zero : constant Integer := Integer'Value ("0");
begin
   Title ("scalar");
   Test ("range", Next in 1 .. 5);
   Test ("choices", Next in 7 | 8 | 2);
   Test ("not in", Next not in 7 | 8 .. 9 | 12);
   Test ("subtype", Next in Small);
   Test ("dynamic predicate", Next in Even);
   Test ("static predicate", Next in Prime);
   Test ("mixed", Next + 1 in Even | 1 .. 3 | Next);
   Test ("one value", Next in 9);
   Test ("real", Real in 1.0 .. 2.0 | 2.5);
   Test ("null range", Next in 5 .. Zero);
   Test ("component", A (Next mod 3 + 1) in 5 | 6);
   Test ("conversion", Float (Next) in 1.0 .. 5.0);
   Test ("attribute", Integer'Max (Next, 3) in 1 .. 5);
   Test ("nested", (if Next in 1 .. 99 then Next else 0) in 1 .. 99);
   Title ("overloaded");
   Test ("light", Pick in Yellow .. Light'(Green));
   Title ("composite");
   Test ("string", Text (3) in Word);
   Test ("string", Text (2) in Word | "aa");
   Test ("access", Allocated in Some_Access);
   Test ("label", New_Label (2) in Short_Label);
   Test ("label", New_Label (3) in Short_Label);
   Title ("controlled");
   Test ("range", New_Ticket (2).Number in 1 .. 3);
   Test ("choices", New_Wallet (2).First.Number in 5 | 3 | 4);
   Test ("operands", New_Ticket (2).Number in
           New_Ticket (1).Number .. New_Ticket (3).Number);
   Test ("tags", New_Permit (1) in Ticket | Permit);
   Test ("tags", New_Permit (1) not in Ticket | Permit'Class);
   if New_Ticket (4).Number in 1 .. 5 then
      Show ("then", 0);
   end if;
   Title ("contracts");
   declare
      subtype Checked is Integer with
        Dynamic_Predicate => Integer'Succ (Next) * 0 + Checked in 1 | 3 | 5;
      procedure P (X : Integer) with Pre => X + Next in Small | 1_000;
      procedure P (X : Integer) is null;
      C : Checked := 3;
   begin
      Show ("C", C);
      P (1_000 - Calls - 1);
   end;
   Title ("quantified expression");
   Test ("all", (for all I in 1 .. 2 => New_Ticket (I).Number in 1 | 2 | 3));
   Title ("end");
end Memberships;
