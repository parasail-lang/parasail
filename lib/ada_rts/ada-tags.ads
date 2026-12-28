--  Ada.Tags (RM 3.9)
--
--  TBD: An External_Tag clause has no effect

package Ada.Tags
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   subtype Tag is A2X.Core.Tags.Tag;
   --  Declared there so that the attribute Tag does not need this package

   function No_Tag return Tag is (A2X.Core.Tags.To_Tag (0));

   function Expanded_Name (T : Tag) return String;
   function Wide_Expanded_Name (T : Tag) return Wide_String;
   function Wide_Wide_Expanded_Name (T : Tag) return Wide_Wide_String;
   function External_Tag (T : Tag) return String;
   function Internal_Tag (External : String) return Tag;

   function Descendant_Tag (External : String; Ancestor : Tag) return Tag;
   function Is_Descendant_At_Same_Level
     (Descendant, Ancestor : Tag) return Boolean;

   function Parent_Tag (T : Tag) return Tag;

   type Tag_Array is array (Positive range <>) of Tag;

   function Interface_Ancestor_Tags (T : Tag) return Tag_Array;

   function Is_Abstract (T : Tag) return Boolean;

   Tag_Error : exception;

end Ada.Tags;
