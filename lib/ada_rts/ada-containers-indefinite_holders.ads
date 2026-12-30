--  Ada.Containers.Indefinite_Holders (RM A.18.18)

with Ada.Finalization;
with Ada.Containers.Tampering;
with Ada.Streams;
with Ada.Strings.Text_Buffers;

generic
   type Element_Type (<>) is private;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Ada.Containers.Indefinite_Holders
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Holder is tagged private;

   function Empty_Holder return Holder
     with Global => null, Use_Formal => null;
   --  In the RM this is a constant

   function Equal_Element (Left, Right : Element_Type) return Boolean
     renames "=";
   overriding function "=" (Left, Right : Holder) return Boolean;

   function Tampering_With_The_Element_Prohibited
     (Container : Holder) return Boolean
     with Global => null, Use_Formal => null;

   function Empty return Holder
     with Global => null, Use_Formal => null;
   function To_Holder (New_Item : Element_Type) return Holder;
   function Is_Empty (Container : Holder) return Boolean
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out Holder);

   function Element (Container : Holder) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out Holder; New_Item : Element_Type);
   procedure Query_Element
     (Container : Holder;
      Process : not null access procedure (Element : Element_Type))
     with Global => null, Use_Formal => null;
   procedure Update_Element
     (Container : in out Holder;
      Process : not null access procedure (Element : in out Element_Type));

   type Element_Access is access Element_Type;
   type Constant_Reference_Type is record
      Element : access constant Element_Type;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;
   type Reference_Type is record
      Element : Element_Access;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;

   function Constant_Reference
     (Container : Holder) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference (Container : in out Holder) return Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out Holder; Source : Holder);
   function Copy (Source : Holder) return Holder;
   procedure Move (Target : in out Holder; Source : in out Holder);
   procedure Swap (Left, Right : in out Holder);

private

   type Holder_Data is limited record
      Item   : Element_Access;  --  Never null
      Counts : aliased Tampering.Tamper_Counts;
   end record;
   type Data_Access is access Holder_Data;

   type Holder is new Ada.Finalization.Controlled with record
      Data : Data_Access;  --  Null if the holder is empty
   end record
     with Put_Image => Put_Image, Read => Read_Items, Write => Write_Items;
   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Holder);
   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Holder);
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Holder);
   overriding procedure Adjust (Container : in out Holder);
   overriding procedure Finalize (Container : in out Holder);

end Ada.Containers.Indefinite_Holders;
