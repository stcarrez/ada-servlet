-----------------------------------------------------------------------
--  servlet-requests-sc -- Servlet Requests on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with GNAT.Sockets;
with GNAT.Sockets.Server;

with Util.Strings;
package body Servlet.Requests.SC is

   use Ada.Strings.Unbounded;
   use HTTP_Server;
   use type Servlet.Parts.SC.Part_List;

   --  Compare two strings ignoring the case.
   function Equal_Ignore_Case (Left, Right : in String) return Boolean;

   function Equal_Ignore_Case (Left, Right : in String) return Boolean is
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for I in Left'Range loop
         if Ada.Characters.Handling.To_Lower (Left (I))
           /= Ada.Characters.Handling.To_Lower (Right (I + (Right'First - Left'First)))
         then
            return False;
         end if;
      end loop;
      return True;
   end Equal_Ignore_Case;

   --  Translate the '+' character into a space character as the query string
   --  was already decoded by the HTTP server.
   function Decode (Value : in String) return String;

   function Decode (Value : in String) return String is
      Result : String := Value;
   begin
      for I in Result'Range loop
         if Result (I) = '+' then
            Result (I) := ' ';
         end if;
      end loop;
      return Result;
   end Decode;

   --  Iterate over the query string parameters and execute the <b>Process</b> procedure.
   procedure Iterate_Query (Req     : in Request;
                            Process : not null access
                              procedure (Name  : in String;
                                         Value : in String));

   procedure Iterate_Query (Req     : in Request;
                            Process : not null access
                              procedure (Name  : in String;
                                         Value : in String)) is
      Query : constant String := Get_Status_Line (HTTP_Client (Req.Client.all)).Query;
      First : Positive := Query'First;
   begin
      while First <= Query'Last loop
         declare
            Sep   : constant Natural := Ada.Strings.Fixed.Index (Query, "&", First);
            Last  : constant Natural := (if Sep = 0 then Query'Last else Sep - 1);
            Item  : constant String  := Query (First .. Last);
            Eq    : constant Natural := Ada.Strings.Fixed.Index (Item, "=");
         begin
            if Eq = 0 then
               Process (Decode (Item), "");
            else
               Process (Decode (Item (Item'First .. Eq - 1)),
                        Decode (Item (Eq + 1 .. Item'Last)));
            end if;
            exit when Sep = 0;
            First := Sep + 1;
         end;
      end loop;
   end Iterate_Query;

   --  Get the value of a query string parameter.  Returns an empty string if not found.
   function Get_Query_Parameter (R : in Request; Name : in String) return String;

   function Get_Query_Parameter (R : in Request; Name : in String) return String is
      Result     : Unbounded_String;
      Query_Name : constant String := Name;

      procedure Set_Value (Param_Name  : in String;
                           Param_Value : in String);

      procedure Set_Value (Param_Name  : in String;
                           Param_Value : in String) is
      begin
         if Equal_Ignore_Case (Param_Name, Query_Name) then
            Result := To_Unbounded_String (Param_Value);
         end if;
      end Set_Value;
   begin
      Iterate_Query (R, Set_Value'Access);
      return To_String (Result);
   end Get_Query_Parameter;

   overriding
   function Get_Parameter (R : Request; Name : String) return String is
      Value : constant String := Get_Query_Parameter (R, Name);
   begin
      if Value'Length > 0 then
         return Value;
      end if;
      return Get_CGI_Value (HTTP_Client (R.Client.all), Name);
   end Get_Parameter;

   --  ------------------------------
   --  Iterate over the request parameters and executes the <b>Process</b> procedure.
   --  ------------------------------
   overriding
   procedure Iterate_Parameters (Req     : in Request;
                                 Process : not null access
                                   procedure (Name  : in String;
                                              Value : in String)) is
   begin
      Iterate_Query (Req, Process);
      for I in 1 .. Get_CGI_Size (HTTP_Client (Req.Client.all)) loop
         Process (Get_CGI_Key (HTTP_Client (Req.Client.all), I),
                  Get_CGI_Value (HTTP_Client (Req.Client.all), I));
      end loop;
   end Iterate_Parameters;

   --  ------------------------------
   --  Set the HTTP client connection received to initialize the request object.
   --  ------------------------------
   procedure Set_Request (Req    : in out Request;
                          Client : access HTTP_Server.HTTP_Client'Class) is
   begin
      Req.Client := Client;
      Req.Pos    := 1;
   end Set_Request;

   --  ------------------------------
   --  Set the buffered request body.
   --  ------------------------------
   procedure Set_Body (Req     : in out Request;
                       Content : in String) is
   begin
      Req.Content := To_Unbounded_String (Content);
      Req.Pos     := 1;
   end Set_Body;

   --  ------------------------------
   --  Set the multipart parts received in the request.
   --  ------------------------------
   procedure Set_Parts (Req   : in out Request;
                        Parts : in Servlet.Parts.SC.Part_List) is
   begin
      Req.Parts := Parts;
   end Set_Parts;

   --  ------------------------------
   --  Returns the name of the HTTP method with which this request was made,
   --  for example, GET, POST, or PUT. Same as the value of the CGI variable
   --  REQUEST_METHOD.
   --  ------------------------------
   overriding
   function Get_Method (Req : in Request) return String is
      M : constant String := HTTP_Method'Image (Get_Method (HTTP_Client (Req.Client.all)));
   begin
      return M (M'First + 5 .. M'Last);
   end Get_Method;

   --  ------------------------------
   --  Returns the name and version of the protocol the request uses in the form
   --  protocol/majorVersion.minorVersion, for example, HTTP/1.1. For HTTP servlets,
   --  the value returned is the same as the value of the CGI variable SERVER_PROTOCOL.
   --  ------------------------------
   overriding
   function Get_Protocol (Req : in Request) return String is
   begin
      if Get_Version (HTTP_Client (Req.Client.all)) >= 1.1 then
         return "HTTP/1.1";
      else
         return "HTTP/1.0";
      end if;
   end Get_Protocol;

   --  ------------------------------
   --  Returns the part of this request's URL from the protocol name up to the query
   --  string in the first line of the HTTP request. The web container does not decode
   --  this String. For example:
   --  First line of HTTP request    Returned Value
   --  POST /some/path.html HTTP/1.1        /some/path.html
   --  GET http://foo.bar/a.html HTTP/1.0       /a.html
   --  HEAD /xyz?a=b HTTP/1.1       /xyz
   --  ------------------------------
   overriding
   function Get_Request_URI (Req : in Request) return String is
      Status : constant Status_Line := Get_Status_Line (HTTP_Client (Req.Client.all));
   begin
      case Status.Kind is
         when Status_Line_Type'(File) =>
            return '/' & Status.File;
         when URI =>
            return '/' & Status.Path;
         when None =>
            return "/";
      end case;
   end Get_Request_URI;

   --  ------------------------------
   --  Returns the value of the specified request header as a String. If the request
   --  did not include a header of the specified name, this method returns null.
   --  If there are multiple headers with the same name, this method returns the
   --  first head in the request. The header name is case insensitive. You can use
   --  this method with any request header.
   --  ------------------------------
   overriding
   function Get_Header (Req  : in Request;
                        Name : in String) return String is
      H : constant Header_Value := HTTP_Server.Value (Name);
   begin
      if Equal_Ignore_Case (Name, "Content-Length") then
         return Util.Strings.Image (Length (Req.Content));
      elsif not H.None and then H.Header in Text_Header'Range then
         return HTTP_Server.Get_Header (HTTP_Client (Req.Client.all), Text_Header (H.Header));
      else
         return "";
      end if;
   end Get_Header;

   --  ------------------------------
   --  Iterate over the request headers and executes the <b>Process</b> procedure.
   --  ------------------------------
   overriding
   procedure Iterate_Headers (Req     : in Request;
                              Process : not null access
                                procedure (Name  : in String;
                                           Value : in String)) is
   begin
      for H in Text_Header'Range loop
         declare
            V : constant String := HTTP_Server.Get_Header (HTTP_Client (Req.Client.all), H);
         begin
            if V'Length > 0 then
               Process (HTTP_Server.Image (H), V);
            end if;
         end;
      end loop;
   end Iterate_Headers;

   --  ------------------------------
   --  Returns all the values of the specified request header as an Enumeration
   --  of String objects.
   --
   --  Some headers, such as Accept-Language can be sent by clients as several headers
   --  each with a different value rather than sending the header as a comma
   --  separated list.
   --
   --  If the request did not include any headers of the specified name, this method
   --  returns an empty Enumeration. The header name is case insensitive. You can use
   --  this method with any request header.
   --  ------------------------------
   overriding
   function Get_Headers (Req  : in Request;
                         Name : in String) return String is
   begin
      return Get_Header (Req, Name);
   end Get_Headers;

   --  ------------------------------
   --  Returns the Internet Protocol (IP) address of the client or last proxy that
   --  sent the request. For HTTP servlets, same as the value of the CGI variable
   --  REMOTE_ADDR.
   --  ------------------------------
   overriding
   function Get_Remote_Addr (Req : in Request) return String is
      use GNAT.Sockets;
   begin
      return Image (GNAT.Sockets.Server.Get_Client_Address
                    (GNAT.Sockets.Server.Connection (HTTP_Client (Req.Client.all))).Addr);
   end Get_Remote_Addr;

   --  ------------------------------
   --  Get the number of parts included in the request.
   --  ------------------------------
   overriding
   function Get_Part_Count (Req : in Request) return Natural is
   begin
      if Req.Parts = null then
         return 0;
      end if;
      return Natural (Parts.SC.Part_Vectors.Length (Req.Parts.all));
   end Get_Part_Count;

   --  ------------------------------
   --  Process the part at the given position and executes the <b>Process</b> operation
   --  with the part object.
   --  ------------------------------
   overriding
   procedure Process_Part (Req      : in out Request;
                           Position : in Positive;
                           Process  : not null access
                             procedure (Data : in Servlet.Parts.Part'Class)) is
   begin
      Parts.SC.Process_Part (Req.Parts, Position, Process);
   end Process_Part;

   --  ------------------------------
   --  Process the part identifed by <b>Id</b> and executes the <b>Process</b> operation
   --  with the part object.
   --  ------------------------------
   overriding
   procedure Process_Part (Req      : in out Request;
                           Id       : in String;
                           Process  : not null access
                             procedure (Data : in Servlet.Parts.Part'Class)) is
   begin
      Parts.SC.Process_Part (Req.Parts, Id, Process);
   end Process_Part;

   --  ------------------------------
   --  Read into the buffer as many bytes as possible and return in
   --  <b>last</b> the position of the last byte read.
   --  ------------------------------
   overriding
   procedure Read (Stream : in out Request;
                   Into   : out Ada.Streams.Stream_Element_Array;
                   Last   : out Ada.Streams.Stream_Element_Offset) is
      use Ada.Streams;
      Data  : constant String := To_String (Stream.Content);
      Count : Natural;
   begin
      if Stream.Pos > Data'Last then
         Last := Into'First - 1;
         return;
      end if;
      Count := Natural'Min (Into'Length, Data'Last - Stream.Pos + 1);
      for I in 0 .. Count - 1 loop
         Into (Into'First + Stream_Element_Offset (I)) :=
           Stream_Element (Character'Pos (Data (Stream.Pos + I)));
      end loop;
      Last := Into'First + Stream_Element_Offset (Count) - 1;
      Stream.Pos := Stream.Pos + Count;
   end Read;

   overriding
   function Create_Input_Stream (Req : in Request) return Servlet.Streams.Input_Stream_Access is
      Result : constant Servlet.Streams.Input_Stream_Access := new Servlet.Streams.Input_Stream;
   begin
      Result.Initialize (Content => To_String (Req.Content));
      return Result;
   end Create_Input_Stream;

end Servlet.Requests.SC;
