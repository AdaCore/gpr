--
--  Copyright (C) 2025, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with GPR2.Containers;
with GPR2.Path_Name;

package GPR2.Build.ALI_Parser is

   type Spec_Body is (U_Spec, U_Body);

   type Object is tagged private;
   --  Object used to store the information extracted from .ali files

   function Create
     (Path : GPR2.Path_Name.Object) return Object;
   --  Create a new instance for the ali file located at "Path".

   function Is_Defined (Self : Object) return Boolean;

   function Parse (Self : in out Object) return Boolean;
   --  Tries to parse the .ali file pointed to by Self. Note that Is_Parsed
   --  won't necessarily return True after this call, if the .ali file could
   --  not be found or contains errors.
   --  Return true if the file was successfully parsed, false otherwise.

   function Is_Parsed (Self : Object) return Boolean;
   --  Returns true when a valid ali file has been parsed.

   procedure Reset (Self : in out Object)
     with Pre  => Self.Is_Defined,
          Post => not Self.Is_Parsed;
   --  Empty the parser cache

   function Path_Name (Self : Object) return Path_Name.Object
   with Pre => Self.Is_Defined;
   --  Path the the ali file represented by Self

   function Dependencies (Self : Object) return GPR2.Containers.Filename_Set
   with Pre => Self.Is_Parsed;
   --  Parse the dependency file names and store them in the provided
   --  'Dep_Names' vector. Returns True upon success.

   function Withed_From_Spec
     (Self          : Object;
      Explicit_Only : Boolean := False) return GPR2.Containers.Name_Set
   with Pre => Self.Is_Parsed;
   --  Units imported by the spec, including unresolved imports. If
   --  Explicit_Only is True, include only explicit withs (W lines) and limited
   --  withs (Y lines); otherwise also include implicit imports (Z lines).

   function Withed_From_Body
     (Self          : Object;
      Explicit_Only : Boolean := False) return GPR2.Containers.Name_Set
   with Pre => Self.Is_Parsed;
   --  Units imported by the body, including unresolved imports. If
   --  Explicit_Only is True, include only explicit withs (W lines) and limited
   --  withs (Y lines); otherwise also include implicit imports (Z lines).


   function Has_Imports (Self : Object) return Boolean
   with Pre => Self.Is_Parsed;
   --  Whether the spec or the body has any explicit or implicit imports

   function Unresolved_Withs (Self : Object) return GPR2.Containers.Name_Set
   with Pre => Self.Is_Parsed;
   --  Units referenced on a W/Y/Z with-line for which the compiler recorded
   --  no source/ALI file at all (a bare "W unit_name%s" with nothing
   --  following).

   function Spec_Needs_Body (Self : Object) return Boolean
   with Pre => Self.Is_Parsed;

   function Linker_Options (Self : Object) return GPR2.Containers.Value_List
   with Pre => Self.Is_Parsed;

   function Version (Self : Object) return String
   with Pre => Self.Is_Parsed;
   --  Parse the ALI file to obtain the version, and return the
   --  "vXX.XXXXXXX".

   function Switches
     (ALI_File : GPR2.Path_Name.Object) return GPR2.Containers.Value_List;

   function Version (ALI_File : GPR2.Path_Name.Object) return String;

private

   type Object is tagged record
      Path                  : GPR2.Path_Name.Object;
      Is_Parsed             : Boolean := False;
      Dependencies          : GPR2.Containers.Filename_Set;
      --  The list of sources this unit depends on
      Spec_Explicit_Imports : GPR2.Containers.Name_Set;
      --  Units explicitly imported by the spec (W/Y lines)
      Body_Explicit_Imports : GPR2.Containers.Name_Set;
      --  Units explicitly imported by the body (W/Y lines)
      Spec_Implicit_Imports : GPR2.Containers.Name_Set;
      --  Units implicitly imported by the spec (Z lines)
      Body_Implicit_Imports : GPR2.Containers.Name_Set;
      --  Units implicitly imported by the body (Z lines)
      Unresolved_Withs      : GPR2.Containers.Name_Set;
      --  Explicit or implicit imports whose with-line had no source/ALI
      --  file recorded by the compiler
      Needs_Body            : Boolean := False;
      --  Whether importing the specs requires a visible body
      Version               : Unbounded_String;
      --  Version of the toolchain that produced the .ALI
      Linker_Options        : GPR2.Containers.Value_List;
      --  Contains the list of pragma Linker_Option present in the source, if
      --  any.
   end record;

   Undefined : constant Object := (others => <>);

   function Is_Defined (Self : Object) return Boolean
   is (Self /= Undefined);

   function Path_Name (Self : Object) return GPR2.Path_Name.Object
   is (Self.Path);

   function Is_Parsed (Self : Object) return Boolean
   is (Self.Is_Parsed);

   function Dependencies (Self : Object) return GPR2.Containers.Filename_Set
   is (Self.Dependencies);

   function Withed_From_Spec
     (Self          : Object;
      Explicit_Only : Boolean := False) return GPR2.Containers.Name_Set
   is (if Explicit_Only then Self.Spec_Explicit_Imports
       else Self.Spec_Explicit_Imports.Union (Self.Spec_Implicit_Imports));

   function Withed_From_Body
     (Self          : Object;
      Explicit_Only : Boolean := False) return GPR2.Containers.Name_Set
   is (if Explicit_Only then Self.Body_Explicit_Imports
       else Self.Body_Explicit_Imports.Union (Self.Body_Implicit_Imports));

   function Has_Imports (Self : Object) return Boolean
   is (not Self.Spec_Explicit_Imports.Is_Empty
       or else not Self.Body_Explicit_Imports.Is_Empty
       or else not Self.Spec_Implicit_Imports.Is_Empty
       or else not Self.Body_Implicit_Imports.Is_Empty);

   function Unresolved_Withs (Self : Object) return GPR2.Containers.Name_Set
   is (Self.Unresolved_Withs);

   function Spec_Needs_Body (Self : Object) return Boolean
   is (Self.Needs_Body);

   function Linker_Options (Self : Object) return GPR2.Containers.Value_List
   is (Self.Linker_Options);

   function Version (Self : Object) return String
   is (-Self.Version);

end GPR2.Build.ALI_Parser;
