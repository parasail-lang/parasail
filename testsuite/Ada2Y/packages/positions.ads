--  The constant is the default of a parameter before its full declaration
package Positions is
   type Cursor is private;
   No_Element : constant Cursor;
   function First (C : Cursor := No_Element) return Cursor;
   procedure Iterate
     (Process : not null access procedure (Position : Cursor));
   function Image (C : Cursor) return String;
private
   type Cursor is record
      N : Integer := 0;
   end record;
   No_Element : constant Cursor := (N => 0);
end Positions;
