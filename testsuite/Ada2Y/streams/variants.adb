--  Only the components of the variant that is present are written

with Ada.Text_IO; use Ada.Text_IO;
with Memory_Streams; use Memory_Streams;
procedure Variants is
   type Origin is (Foreign, Domestic);
   type Sale (Buyer : Origin) is record
      Name : String (1 .. 6);
      Item : Boolean := False;
      case Buyer is
         when Foreign => Quantity : Boolean;
         when Domestic => Cash : Boolean;
      end case;
   end record;
   type Arr is array (Positive range <>) of Sale (Domestic);
   S : aliased Memory_Stream (2000);
   S1 : Sale (Domestic) := (Domestic, "Buyer1", False, True);
   S2 : Sale := (Domestic, "Buyer2", True, False);
   X : Sale (Domestic); A : Arr (1 .. 2);
begin
   Sale'Write (S'Access, S1); Sale'Write (S'Access, S2); Sale'Write (S'Access, S1);
   Put_Line (Used (S)'Image);
   Sale'Read (S'Access, X);
   Put_Line (X.Name & X.Item'Image & X.Cash'Image & Boolean'Image (X = S1));
   for I in 1 .. 2 loop Sale'Read (S'Access, A (I)); end loop;
   Put_Line (A (1).Name & A (2).Name & Boolean'Image (A (1) = S2) & Boolean'Image (A (2) /= S1));
   Put_Line (A (1).Buyer'Image & A (1).Item'Image & A (1).Cash'Image & A (2).Cash'Image);
end Variants;
