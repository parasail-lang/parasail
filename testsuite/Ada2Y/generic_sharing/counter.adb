package body Counter is
   Count : Integer := 10;
   function Next return Integer is
   begin
      Count := Count + 1;
      return Count;
   end Next;
end Counter;
