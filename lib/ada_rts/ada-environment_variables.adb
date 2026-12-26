with Host_IO; use Host_IO;
package body Ada.Environment_Variables is

   function Call_Host (Op : Integer; Name, Value : String := "")
     return String is
   --  Return a digit that tells whether Op succeeded, and the result
     (Text_Of
        (Host_Environment
           (Op, Standard."to_univ" (Name), Standard."to_univ" (Value))));

   function Value (Name : String) return String is
      Result : constant String := Call_Host (Env_Value, Name);
   begin
      if Result (Result'First) = '0' then
         raise Constraint_Error with
           "there is no environment variable " & Name;
      end if;
      return Result (Result'First + 1 .. Result'Last);
   end Value;

   function Value (Name : String; Default : String) return String is
     (if Exists (Name) then Value (Name) else Default);

   function Exists (Name : String) return Boolean is
      Result : constant String := Call_Host (Env_Value, Name);
   begin
      return Result (Result'First) /= '0';
   end Exists;

   procedure Update (Op : Integer; Name, Value : String := "") is
      Result : constant String := Call_Host (Op, Name, Value);
   begin
      if Result (Result'First) = '0' then
         raise Constraint_Error with
           "the environment variable cannot be set: " & Name;
      end if;
   end Update;

   procedure Set (Name : String; Value : String) is
   begin
      Update (Env_Set, Name, Value);
   end Set;

   procedure Clear (Name : String) is
   begin
      Update (Env_Clear, Name);
   end Clear;

   procedure Clear is
   begin
      Update (Env_Clear_All);
   end Clear;

   procedure Iterate
     (Process : not null access procedure (Name, Value : String))
   is
      --  Each variable is Name=Value, followed by a null character
      Items : constant String := Call_Host (Env_All);
      Start : Positive := Items'First + 1;
      Equal : Natural := 0;
   begin
      for I in Items'First + 1 .. Items'Last loop
         if Items (I) = Character'Val (0) then
            if Equal > 0 then
               Process
                 (Name  => Items (Start .. Equal - 1),
                  Value => Items (Equal + 1 .. I - 1));
            end if;
            Start := I + 1;
            Equal := 0;
         elsif Equal = 0 and then I > Start and then Items (I) = '=' then
            Equal := I;
         end if;
      end loop;
   end Iterate;

end Ada.Environment_Variables;
