--  Operations of the user that are not called by name

with Ada.Streams.Storage.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
with Messages;    use Messages;

procedure Called_Implicitly is
   Stream : aliased Ada.Streams.Storage.Unbounded.Stream_Type;
   Free   : Message;
   Fixed  : Message (2) := (2, "--");
   Both   : Two;
begin
   Message'Write (Stream'Access, (2, "ab"));
   Message'Read (Stream'Access, Free);
   Put_Line (Free.Text);
   Message'Write (Stream'Access, (2, "cd"));
   Message'Read (Stream'Access, Fixed);
   Put_Line (Fixed.Text);
   Message'Write (Stream'Access, (3, "efg"));
   Message'Read (Stream'Access, Fixed);
   Put_Line (Fixed.Text);

   Two'Write (Stream'Access, ((1, "h"), (2, "ij")));
   Two'Read (Stream'Access, Both);
   Put_Line (Both.First.Text & Both.Second.Text);

   declare
      One   : Managed;
      Three : Managed (3);
   begin
      Put_Line (One'Constrained'Image & Three'Constrained'Image);
   end;
end Called_Implicitly;
