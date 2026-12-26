package body Positions is
   function First (C : Cursor := No_Element) return Cursor is (N => C.N + 1);
   procedure Iterate
     (Process : not null access procedure (Position : Cursor)) is
   begin
      for I in 1 .. 3 loop
         Process ((N => I));
      end loop;
   end Iterate;
   function Image (C : Cursor) return String is (Integer'Image (C.N));
end Positions;
