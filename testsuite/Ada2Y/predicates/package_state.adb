with Ada.Text_IO; use Ada.Text_IO;
procedure Package_State is
   --  A predicate that calls a function that uses a variable of a local package
   package P is
      type Even is private;
      function Is_Even (X : Even) return Boolean;
      function Make (N : Integer) return Even;
      subtype Checked is Even with Dynamic_Predicate => Is_Even (Checked);
      Inverted : Boolean := False;
   private
      type Even is new Integer;
      function Is_Even (X : Even) return Boolean is
        ((X mod 2 = 0) /= Inverted);
      function Make (N : Integer) return Even is (Even (N));
   end P;
   X : P.Checked := P.Make (4);
begin
   Put_Line (P.Is_Even (X)'Image);
   P.Inverted := True;
   X := P.Make (5);
   Put_Line (P.Is_Even (X)'Image);
   Put_Line (Boolean'(P.Make (6) in P.Checked)'Image);
end Package_State;
