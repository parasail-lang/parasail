--  The tested value must have the type of the subtype

procedure Membership is
   type Small is range 1 .. 10;
   subtype Tiny is Small range 1 .. 3;
   type Color is (Red, Green);
   I : Small := 2;
   C : Color := Red;
   B : Boolean;
begin
   B := I in Tiny;
   B := I in Integer;                               --  ERROR
   B := I not in Tiny | 7;
   B := C in Small;                                 --  ERROR
end Membership;
