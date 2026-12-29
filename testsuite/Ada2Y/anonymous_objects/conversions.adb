--  Conversions of a class-wide result, and tests of its tag
with Tickets; use Tickets; use Tickets.Office;
procedure Conversions is
   X : Integer;

   function Converted return Ticket is (Ticket (New_Permit (4)));

   function Converted_Class return Ticket'Class is
     (Ticket'Class (New_Permit (5)));

   function Extended return Ticket is
   begin
      return T : Ticket := Ticket (New_Permit (6)) do
         Show ("T", T.Number);
      end return;
   end Extended;

   procedure Look (T : Ticket) is
   begin
      Show ("look", T.Number);
   end Look;

   procedure Look_Class (T : Ticket'Class) is
   begin
      Show ("class", (if T in Permit then Permit (T).Fee else 0));
   end Look_Class;
begin
   Title ("prefix");
   X := Ticket (New_Permit (1)).Number;
   Show ("X", X);
   X := Permit (New_Permit (1)).Fee;
   Show ("X", X);
   X := Ticket (Permit (New_Permit (2))).Number;
   Show ("X", X);
   X := Ticket'Class (New_Permit (3)).Number;
   Show ("X", X);
   Title ("prefix, wrong tag");
   begin
      X := Permit (Ticket'Class (New_Ticket (3))).Fee;
      Show ("X", X);
   exception
      when others => Show ("failed", 0);
   end;
   Title ("initial value");
   declare
      A : Ticket := Ticket (New_Permit (2));
      B : constant Permit := Permit (New_Permit (3));
      C : constant Ticket'Class := New_Permit (4);
      D : constant Ticket'Class := Ticket'Class (New_Permit (5));
   begin
      Show ("A", A.Number);
      Show ("B", B.Number);
      Show ("C", C.Number);
      Show ("D", D.Number);
   end;
   Title ("assignment");
   declare
      T : Ticket;
      P : Permit;
   begin
      T := Ticket (New_Permit (2));
      Show ("T", T.Number);
      P := Permit (New_Permit (3));
      Show ("P", P.Number);
      T := Ticket (P);
      Show ("T", T.Number);
      T := Ticket (Permit (New_Permit (4)));
      Show ("T", T.Number);
   end;
   Title ("result");
   Show ("result", Converted.Number);
   Show ("result", Converted_Class.Number);
   Show ("result", Extended.Number);
   declare
      T : constant Ticket := Converted;
      C : constant Ticket'Class := Converted_Class;
   begin
      Show ("T", T.Number);
      Show ("C", C.Number);
   end;
   Title ("parameter");
   Look (Ticket (New_Permit (7)));
   Look (Ticket (Permit (New_Permit (7))));
   Look_Class (New_Permit (8));
   Look_Class (Ticket'Class (New_Permit (8)));
   Look_Class (New_Ticket (9));
   Title ("component");
   declare
      W : Wallet := (First => Ticket (New_Permit (1)), Count => 1);
      R : Roll := (1 => Ticket (New_Permit (2)), 2 => New_Ticket (3));
   begin
      Show ("W", W.First.Number);
      Show ("R", R (1).Number);
      W.First := R (2);
      Show ("W", W.First.Number);
   end;
   Title ("renaming");
   declare
      T : Ticket renames Ticket (New_Permit (1));
      N : Integer renames Permit (New_Permit (2)).Fee;
   begin
      Show ("T", T.Number);
      Show ("N", N);
   end;
   Title ("membership");
   if New_Permit (1) in Permit then
      Show ("permit", 1);
   end if;
   if New_Permit (1) in Permit'Class then
      Show ("permit class", 1);
   end if;
   if New_Permit (1) not in Ticket then
      Show ("not a ticket", 1);
   end if;
   Title ("end");
end Conversions;
