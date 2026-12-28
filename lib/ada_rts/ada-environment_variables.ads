--  Ada.Environment_Variables (RM A.17)

package Ada.Environment_Variables
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   function Value (Name : String) return String;
   function Value (Name : String; Default : String) return String;
   function Exists (Name : String) return Boolean;
   procedure Set (Name : String; Value : String);
   procedure Clear (Name : String);
   procedure Clear;

   procedure Iterate
     (Process : not null access procedure (Name, Value : String))
     with Allows_Exit;

end Ada.Environment_Variables;
