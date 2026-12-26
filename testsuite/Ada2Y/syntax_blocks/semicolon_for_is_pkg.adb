package body Semicolon_For_Is_Pkg is
   procedure First;
      M : Integer := 1;
   begin
      M := M + 1;
   end First;

   procedure Second is
   begin
      First;
   end Second;
end Semicolon_For_Is_Pkg;
