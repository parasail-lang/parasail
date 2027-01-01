--  A use clause can depend on another one, which depends on a third one
with Ada.Text_IO;
procedure Chains is
begin
   declare
      package P is
         package Q is
            package R is
               X : Integer := 5;
            end R;
            use R;
            Y : Integer := X;
         end Q;
         use Q; use R;
         Z : Integer := Q.Y;
      end P;
      use P; use Q; use R;
   begin
      Ada.Text_IO.Put_Line (Integer'Image (X + P.Z));
   end;
end Chains;
