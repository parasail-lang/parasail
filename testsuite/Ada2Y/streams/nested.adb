--  Records with components that are records and constrained arrays

with Ada.Text_IO; use Ada.Text_IO;
with Memory_Streams; use Memory_Streams;
procedure Nested is
   subtype Str is String (1 .. 4);
   type Origin is (Here, There);
   type Product is record
      Item : Str; Id : Natural range 1 .. 100; Where : Origin; Cost : Float;
   end record;
   type Region is (North, South, West);
   type Sale is record P : Product; B : Boolean; R : Region; end record;
   type Stats is array (Region, 1 .. 2) of Natural;
   S : aliased Memory_Stream (2000);
   P1 : Product := ("abcd", 7, There, 2.5); P2 : Product;
   S1 : Sale := (P1, True, West); S2 : Sale;
   T1 : Stats := ((1, 2), (3, 4), (5, 6)); T2 : Stats;
begin
   Product'Write (S'Access, P1); Sale'Write (S'Access, S1);
   Stats'Write (S'Access, T1);
   Product'Read (S'Access, P2); Sale'Read (S'Access, S2);
   Stats'Read (S'Access, T2);
   Put_Line (Boolean'Image (P1 = P2) & Boolean'Image (S1 = S2)
      & Boolean'Image (T1 = T2) & P2.Item & P2.Id'Image & P2.Where'Image);
end Nested;
