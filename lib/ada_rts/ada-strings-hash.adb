function Ada.Strings.Hash (Key : String) return Containers.Hash_Type is
   use type Containers.Hash_Type;
   Result : Containers.Hash_Type := 5381;
begin
   for I in Key'Range loop
      Result := Result * 33 + Character'Pos (Key (I));
   end loop;
   return Result;
end Ada.Strings.Hash;
