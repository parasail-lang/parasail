--  Each literal marked with ERROR is illegal

procedure Literals is
   A : Integer := 2#102#;                           --  ERROR
   B : Integer := 1#0#;                             --  ERROR
   C : Integer := 5E-1;                             --  ERROR
   D : Float := 7#7.6#;                             --  ERROR
   E : Integer := 16#FF#E1;
begin
   null;
end Literals;
