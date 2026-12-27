procedure Names is
   N : Integer := 0;
   F : Float := 0.0;
begin
   N := (declare X : constant Integer := Y;         --  too early
                 Y : constant Integer := 2; begin X);
   N := (declare Z : constant Integer := 2; begin 1) + Z;   --  too late
   F := (declare begin N);                          --  wrong type
   if (declare L : constant Integer := 3; begin L) then     --  wrong type
      null;
   end if;
end Names;
