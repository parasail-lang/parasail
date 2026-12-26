procedure Semicolon_For_Is is
   N : Integer := 0;

   procedure First;
   begin
      N := N + 1;
   end First;

   procedure Second (By : Integer);
      M : Integer := By;
   begin
      N := N + M;
   end Second;

   function Third return Integer;
      M : Integer := 3;
   begin
      return N + M;
   end;
begin
   First;
   Second (Third);
end Semicolon_For_Is;
