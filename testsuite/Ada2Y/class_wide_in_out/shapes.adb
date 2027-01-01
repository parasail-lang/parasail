with Ada.Text_IO; use Ada.Text_IO;
package body Shapes is
   procedure Set (S : in out Shape; To : Integer) is
   begin
      S := (Id => To, Name => To_Unbounded_String ("shape" & To'Image));
   end Set;

   procedure Swap (A, B : in out Shape) is
      Old : constant Shape := A;
   begin
      A := B;
      B := Old;
   end Swap;

   function Image (S : Shape) return String is
     (S.Id'Image & " " & To_String (S.Name));

   procedure Set (S : in out Circle; To : Integer) is
   begin
      S := (Id => To, Name => To_Unbounded_String ("circle" & To'Image),
            Radius => 10 * To);
   end Set;

   procedure Swap (A, B : in out Circle) is
      Old : constant Circle := A;
   begin
      A := B;
      B := Old;
   end Swap;

   function Image (S : Circle) return String is
     (Image (Shape (S)) & S.Radius'Image);

   procedure Adjust (T : in out Tracked) is
   begin
      Put_Line ("adjust" & T.Id'Image);
      T.Id := T.Id + 100;
   end Adjust;

   procedure Finalize (T : in out Tracked) is
   begin
      Put_Line ("finalize" & T.Id'Image);
   end Finalize;

   procedure Clear (E : in out Empty) is
   begin
      E := (null record);
      Put_Line ("clear");
   end Clear;

   procedure Fill (S : in out Sized; C : Character) is
   begin
      S := (Last => S.Last, Text => (others => C));
   end Fill;
end Shapes;
