structure Headers =
struct
  datatype t =
  (* Permanent fields *)
    Wildcard
  | X_Frame_Options
  | X_Content_Type_Options
  | WWW_Authenticate
  | Want_Unencoded_Digest
  | Want_Repr_Digest
  | Want_Content_Digest
  | Via
  | Vary
  | Variant_Vary
  | User_Agent
  | Use_As_Dictionary
  | Urgency
  | Upgrade
  | Unencoded_Digest
  | TTL
  | Transfer_Encoding
  | Trailer
  | Tracestate
  | Traceparent
  | Topic
  | Timeout
  | TE
  | TCN
  | Sunset
  | Strict_Transport_Security
  | Status_URI
  | SoapAction
  | SLUG
  | Signature_Input
  | Signature
  | Set_Txn
  | Set_Cookie
  | Server_Timing
  | Server
  | Sec_WebSocket_Version
  | Sec_WebSocket_Protocol
  | Sec_WebSocket_Key
  | Sec_WebSocket_Extensions
  | Sec_WebSocket_Accept
  | Sec_Token_Binding
  | Sec_Purpose
  | Sec_Fetch_User
  | Sec_Fetch_Site
  | Sec_Fetch_Mode
  | Sec_Fetch_Dest
  | Schedule_Tag
  | Schedule_Reply
  | Retry_After
  | Repr_Digest
  | Replay_Nonce
  | Refresh
  | Referrer_Policy
  | Referer
  | Redirect_Ref
  | Range
  | Public_Key_Pins_Report_Only
  | Public_Key_Pins
  | Proxy_Status
  | Proxy_Authorization
  | Proxy_Authentication_Info
  | Proxy_Authenticate
  | Priority
  | Preference_Applied
  | Prefer
  | Position
  | Ping_To
  | Ping_From
  | Overwrite
  | OSLC_Core_Version
  | OSCORE
  | Origin_Agent_Cluster
  | Origin
  | Ordering_Type
  | Optional_WWW_Authenticate
  | OData_Version
  | OData_MaxVersion
  | OData_Isolation
  | OData_EntityId
  | NEL
  | Negotiate
  | MIME_Version
  | Meter
  | Memento_Datetime
  | Max_Forwards
  | Lock_Token
  | Location
  | Link_Template
  | Link
  | Last_Modified
  | Last_Event_ID
  | Label
  | Keep_Alive
  | Incremental
  | Include_Referred_Token_Binding_ID
  | IM
  | If_Unmodified_Since
  | If_Schedule_Tag_Match
  | If_Range
  | If_None_Match
  | If_Modified_Since
  | If_Match
  | If
  | Host
  | Hobareg
  | From
  | Forwarded
  | Expires
  | Expect
  | ETag
  | Early_Data
  | DPoP_Nonce
  | DPoP
  | Dictionary_ID
  | Detached_JWS
  | Destination
  | Depth
  | Deprecation
  | Delta_Base
  | DAV
  | Date
  | DASL
  | Cross_Origin_Resource_Policy
  | Cross_Origin_Opener_Policy_Report_Only
  | Cross_Origin_Opener_Policy
  | Cross_Origin_Embedder_Policy_Report_Only
  | Cross_Origin_Embedder_Policy
  | Cookie
  | Content_Type
  | Content_Security_Policy_Report_Only
  | Content_Security_Policy
  | Content_Range
  | Content_Location
  | Content_Length
  | Content_Language
  | Content_Encoding
  | Content_Disposition
  | Content_Digest
  | Connection
  | Concealed_Auth_Export
  | Close
  | Client_Cert_Chain
  | Client_Cert
  | Clear_Site_Data
  | Cert_Not_Before
  | Cert_Not_After
  | CDN_Loop
  | CDN_Cache_Control
  | Capsule_Protocol
  | CalDAV_Timezones
  | Cal_Managed_ID
  | Cache_Status
  | Cache_Groups
  | Cache_Group_Invalidation
  | Cache_Control
  | Available_Dictionary
  | Authorization
  | Authentication_Info
  | Authentication_Control
  | Apply_To_Redirect_Ref
  | Alternates
  | Alt_Used
  | Alt_Svc
  | ALPN
  | Allow
  | Age
  | Access_Control_Request_Method
  | Access_Control_Request_Headers
  | Access_Control_Max_Age
  | Access_Control_Expose_Headers
  | Access_Control_Allow_Origin
  | Access_Control_Allow_Methods
  | Access_Control_Allow_Headers
  | Access_Control_Allow_Credentials
  | Accept_Signature
  | Accept_Ranges
  | Accept_Query
  | Accept_Post
  | Accept_Patch
  | Accept_Language
  | Accept_Features
  | Accept_Encoding
  | Accept_Datetime
  | Accept_CH
  | Accept_Additions
  | Accept
  | A_IM
  (* Provisional fields *)
  | Timing_Allow_Origin
  | Surrogate_Control
  | Surrogate_Capability
  | Sec_GPC
  | Sec_Fetch_Storage_Access
  | Reporting_Endpoints
  | Repeatability_Result
  | Repeatability_Request_ID
  | Repeatability_First_Sent
  | Repeatability_Client_ID
  | Permissions_Policy
  | Isolation
  | EDIINT_Features
  | CTA_Common_Access_Token
  | Configuration_Context
  | CMSD_Static
  | CMSD_Dynamic
  | CMCD_Status
  | CMCD_Session
  | CMCD_Request
  | CMCD_Object
  | AMP_Cache_Transform
  | Activate_Storage_Access
  (* Deprecated fields *)
  | Protocol_Query
  | Protocol_Info
  | Pragma
  | Expect_CT
  | Differential_ID
  | Content_ID
  | C_PEP_Info
  | Accept_Charset
  (* Obsoleted fields *)
  | Warning
  | Want_Digest
  | URI
  | SetProfile
  | Set_Cookie2
  | Security_Scheme
  | Safe
  | Referer_Root
  | Public
  | Proxy_Instruction
  | Proxy_Features
  | Protocol_Request
  | Protocol
  | ProfileObject
  | PICS_Label
  | PEP_Info
  | PEP
  | P3P
  | Opt
  | Method_Check_Expires
  | Method_Check
  | Man
  | HTTP2_Settings
  | GetProfile
  | Ext
  | Digest
  | Derived_From
  | Default_Style
  | Cookie2
  | Content_Version
  | Content_Style_Type
  | Content_Script_Type
  | Content_MD5
  | Content_Base
  | C_PEP
  | C_Opt
  | C_Man
  | C_Ext
  | Access_Control
  | Other
  val show =
    fn Wildcard => "Wildcard"
     | X_Frame_Options => "X_Frame_Options"
     | X_Content_Type_Options => "X_Content_Type_Options"
     | WWW_Authenticate => "WWW_Authenticate"
     | Want_Unencoded_Digest => "Want_Unencoded_Digest"
     | Want_Repr_Digest => "Want_Repr_Digest"
     | Want_Content_Digest => "Want_Content_Digest"
     | Via => "Via"
     | Vary => "Vary"
     | Variant_Vary => "Variant_Vary"
     | User_Agent => "User_Agent"
     | Use_As_Dictionary => "Use_As_Dictionary"
     | Urgency => "Urgency"
     | Upgrade => "Upgrade"
     | Unencoded_Digest => "Unencoded_Digest"
     | TTL => "TTL"
     | Transfer_Encoding => "Transfer_Encoding"
     | Trailer => "Trailer"
     | Tracestate => "Tracestate"
     | Traceparent => "Traceparent"
     | Topic => "Topic"
     | Timeout => "Timeout"
     | TE => "TE"
     | TCN => "TCN"
     | Sunset => "Sunset"
     | Strict_Transport_Security => "Strict_Transport_Security"
     | Status_URI => "Status_URI"
     | SoapAction => "SoapAction"
     | SLUG => "SLUG"
     | Signature_Input => "Signature_Input"
     | Signature => "Signature"
     | Set_Txn => "Set_Txn"
     | Set_Cookie => "Set_Cookie"
     | Server_Timing => "Server_Timing"
     | Server => "Server"
     | Sec_WebSocket_Version => "Sec_WebSocket_Version"
     | Sec_WebSocket_Protocol => "Sec_WebSocket_Protocol"
     | Sec_WebSocket_Key => "Sec_WebSocket_Key"
     | Sec_WebSocket_Extensions => "Sec_WebSocket_Extensions"
     | Sec_WebSocket_Accept => "Sec_WebSocket_Accept"
     | Sec_Token_Binding => "Sec_Token_Binding"
     | Sec_Purpose => "Sec_Purpose"
     | Sec_Fetch_User => "Sec_Fetch_User"
     | Sec_Fetch_Site => "Sec_Fetch_Site"
     | Sec_Fetch_Mode => "Sec_Fetch_Mode"
     | Sec_Fetch_Dest => "Sec_Fetch_Dest"
     | Schedule_Tag => "Schedule_Tag"
     | Schedule_Reply => "Schedule_Reply"
     | Retry_After => "Retry_After"
     | Repr_Digest => "Repr_Digest"
     | Replay_Nonce => "Replay_Nonce"
     | Refresh => "Refresh"
     | Referrer_Policy => "Referrer_Policy"
     | Referer => "Referer"
     | Redirect_Ref => "Redirect_Ref"
     | Range => "Range"
     | Public_Key_Pins_Report_Only => "Public_Key_Pins_Report_Only"
     | Public_Key_Pins => "Public_Key_Pins"
     | Proxy_Status => "Proxy_Status"
     | Proxy_Authorization => "Proxy_Authorization"
     | Proxy_Authentication_Info => "Proxy_Authentication_Info"
     | Proxy_Authenticate => "Proxy_Authenticate"
     | Priority => "Priority"
     | Preference_Applied => "Preference_Applied"
     | Prefer => "Prefer"
     | Position => "Position"
     | Ping_To => "Ping_To"
     | Ping_From => "Ping_From"
     | Overwrite => "Overwrite"
     | OSLC_Core_Version => "OSLC_Core_Version"
     | OSCORE => "OSCORE"
     | Origin_Agent_Cluster => "Origin_Agent_Cluster"
     | Origin => "Origin"
     | Ordering_Type => "Ordering_Type"
     | Optional_WWW_Authenticate => "Optional_WWW_Authenticate"
     | OData_Version => "OData_Version"
     | OData_MaxVersion => "OData_MaxVersion"
     | OData_Isolation => "OData_Isolation"
     | OData_EntityId => "OData_EntityId"
     | NEL => "NEL"
     | Negotiate => "Negotiate"
     | MIME_Version => "MIME_Version"
     | Meter => "Meter"
     | Memento_Datetime => "Memento_Datetime"
     | Max_Forwards => "Max_Forwards"
     | Lock_Token => "Lock_Token"
     | Location => "Location"
     | Link_Template => "Link_Template"
     | Link => "Link"
     | Last_Modified => "Last_Modified"
     | Last_Event_ID => "Last_Event_ID"
     | Label => "Label"
     | Keep_Alive => "Keep_Alive"
     | Incremental => "Incremental"
     | Include_Referred_Token_Binding_ID => "Include_Referred_Token_Binding_ID"
     | IM => "IM"
     | If_Unmodified_Since => "If_Unmodified_Since"
     | If_Schedule_Tag_Match => "If_Schedule_Tag_Match"
     | If_Range => "If_Range"
     | If_None_Match => "If_None_Match"
     | If_Modified_Since => "If_Modified_Since"
     | If_Match => "If_Match"
     | If => "If"
     | Host => "Host"
     | Hobareg => "Hobareg"
     | From => "From"
     | Forwarded => "Forwarded"
     | Expires => "Expires"
     | Expect => "Expect"
     | ETag => "ETag"
     | Early_Data => "Early_Data"
     | DPoP_Nonce => "DPoP_Nonce"
     | DPoP => "DPoP"
     | Dictionary_ID => "Dictionary_ID"
     | Detached_JWS => "Detached_JWS"
     | Destination => "Destination"
     | Depth => "Depth"
     | Deprecation => "Deprecation"
     | Delta_Base => "Delta_Base"
     | DAV => "DAV"
     | Date => "Date"
     | DASL => "DASL"
     | Cross_Origin_Resource_Policy => "Cross_Origin_Resource_Policy"
     | Cross_Origin_Opener_Policy_Report_Only =>
      "Cross_Origin_Opener_Policy_Report_Only"
     | Cross_Origin_Opener_Policy => "Cross_Origin_Opener_Policy"
     | Cross_Origin_Embedder_Policy_Report_Only =>
      "Cross_Origin_Embedder_Policy_Report_Only"
     | Cross_Origin_Embedder_Policy => "Cross_Origin_Embedder_Policy"
     | Cookie => "Cookie"
     | Content_Type => "Content_Type"
     | Content_Security_Policy_Report_Only =>
      "Content_Security_Policy_Report_Only"
     | Content_Security_Policy => "Content_Security_Policy"
     | Content_Range => "Content_Range"
     | Content_Location => "Content_Location"
     | Content_Length => "Content_Length"
     | Content_Language => "Content_Language"
     | Content_Encoding => "Content_Encoding"
     | Content_Disposition => "Content_Disposition"
     | Content_Digest => "Content_Digest"
     | Connection => "Connection"
     | Concealed_Auth_Export => "Concealed_Auth_Export"
     | Close => "Close"
     | Client_Cert_Chain => "Client_Cert_Chain"
     | Client_Cert => "Client_Cert"
     | Clear_Site_Data => "Clear_Site_Data"
     | Cert_Not_Before => "Cert_Not_Before"
     | Cert_Not_After => "Cert_Not_After"
     | CDN_Loop => "CDN_Loop"
     | CDN_Cache_Control => "CDN_Cache_Control"
     | Capsule_Protocol => "Capsule_Protocol"
     | CalDAV_Timezones => "CalDAV_Timezones"
     | Cal_Managed_ID => "Cal_Managed_ID"
     | Cache_Status => "Cache_Status"
     | Cache_Groups => "Cache_Groups"
     | Cache_Group_Invalidation => "Cache_Group_Invalidation"
     | Cache_Control => "Cache_Control"
     | Available_Dictionary => "Available_Dictionary"
     | Authorization => "Authorization"
     | Authentication_Info => "Authentication_Info"
     | Authentication_Control => "Authentication_Control"
     | Apply_To_Redirect_Ref => "Apply_To_Redirect_Ref"
     | Alternates => "Alternates"
     | Alt_Used => "Alt_Used"
     | Alt_Svc => "Alt_Svc"
     | ALPN => "ALPN"
     | Allow => "Allow"
     | Age => "Age"
     | Access_Control_Request_Method => "Access_Control_Request_Method"
     | Access_Control_Request_Headers => "Access_Control_Request_Headers"
     | Access_Control_Max_Age => "Access_Control_Max_Age"
     | Access_Control_Expose_Headers => "Access_Control_Expose_Headers"
     | Access_Control_Allow_Origin => "Access_Control_Allow_Origin"
     | Access_Control_Allow_Methods => "Access_Control_Allow_Methods"
     | Access_Control_Allow_Headers => "Access_Control_Allow_Headers"
     | Access_Control_Allow_Credentials => "Access_Control_Allow_Credentials"
     | Accept_Signature => "Accept_Signature"
     | Accept_Ranges => "Accept_Ranges"
     | Accept_Query => "Accept_Query"
     | Accept_Post => "Accept_Post"
     | Accept_Patch => "Accept_Patch"
     | Accept_Language => "Accept_Language"
     | Accept_Features => "Accept_Features"
     | Accept_Encoding => "Accept_Encoding"
     | Accept_Datetime => "Accept_Datetime"
     | Accept_CH => "Accept_CH"
     | Accept_Additions => "Accept_Additions"
     | Accept => "Accept"
     | A_IM (* Provisional fields *) => "A_IM"
     | Timing_Allow_Origin => "Timing_Allow_Origin"
     | Surrogate_Control => "Surrogate_Control"
     | Surrogate_Capability => "Surrogate_Capability"
     | Sec_GPC => "Sec_GPC"
     | Sec_Fetch_Storage_Access => "Sec_Fetch_Storage_Access"
     | Reporting_Endpoints => "Reporting_Endpoints"
     | Repeatability_Result => "Repeatability_Result"
     | Repeatability_Request_ID => "Repeatability_Request_ID"
     | Repeatability_First_Sent => "Repeatability_First_Sent"
     | Repeatability_Client_ID => "Repeatability_Client_ID"
     | Permissions_Policy => "Permissions_Policy"
     | Isolation => "Isolation"
     | EDIINT_Features => "EDIINT_Features"
     | CTA_Common_Access_Token => "CTA_Common_Access_Token"
     | Configuration_Context => "Configuration_Context"
     | CMSD_Static => "CMSD_Static"
     | CMSD_Dynamic => "CMSD_Dynamic"
     | CMCD_Status => "CMCD_Status"
     | CMCD_Session => "CMCD_Session"
     | CMCD_Request => "CMCD_Request"
     | CMCD_Object => "CMCD_Object"
     | AMP_Cache_Transform => "AMP_Cache_Transform"
     | Activate_Storage_Access (* Deprecated fields *) =>
      "Activate_Storage_Access"
     | Protocol_Query => "Protocol_Query"
     | Protocol_Info => "Protocol_Info"
     | Pragma => "Pragma"
     | Expect_CT => "Expect_CT"
     | Differential_ID => "Differential_ID"
     | Content_ID => "Content_ID"
     | C_PEP_Info => "C_PEP_Info"
     | Accept_Charset (* Obsoleted fields *) => "Accept_Charset"
     | Warning => "Warning"
     | Want_Digest => "Want_Digest"
     | URI => "URI"
     | SetProfile => "SetProfile"
     | Set_Cookie2 => "Set_Cookie2"
     | Security_Scheme => "Security_Scheme"
     | Safe => "Safe"
     | Referer_Root => "Referer_Root"
     | Public => "Public"
     | Proxy_Instruction => "Proxy_Instruction"
     | Proxy_Features => "Proxy_Features"
     | Protocol_Request => "Protocol_Request"
     | Protocol => "Protocol"
     | ProfileObject => "ProfileObject"
     | PICS_Label => "PICS_Label"
     | PEP_Info => "PEP_Info"
     | PEP => "PEP"
     | P3P => "P3P"
     | Opt => "Opt"
     | Method_Check_Expires => "Method_Check_Expires"
     | Method_Check => "Method_Check"
     | Man => "Man"
     | HTTP2_Settings => "HTTP2_Settings"
     | GetProfile => "GetProfile"
     | Ext => "Ext"
     | Digest => "Digest"
     | Derived_From => "Derived_From"
     | Default_Style => "Default_Style"
     | Cookie2 => "Cookie2"
     | Content_Version => "Content_Version"
     | Content_Style_Type => "Content_Style_Type"
     | Content_Script_Type => "Content_Script_Type"
     | Content_MD5 => "Content_MD5"
     | Content_Base => "Content_Base"
     | C_PEP => "C_PEP"
     | C_Opt => "C_Opt"
     | C_Man => "C_Man"
     | C_Ext => "C_Ext"
     | Access_Control => "Access_Control"
     | Other => "Other"

  fun fromSpan buf (span: Span.t) =
    case #len span of
      1 => if Span.equalString buf span "*" then Wildcard else Other
    | 2 =>
        if Span.equalString buf span "te" then TE
        else if Span.equalString buf span "im" then IM
        else if Span.equalString buf span "if" then If
        else Other
    | 3 =>
        if Span.equalString buf span "via" then Via
        else if Span.equalString buf span "uri" then URI
        else if Span.equalString buf span "ttl" then TTL
        else if Span.equalString buf span "tcn" then TCN
        else if Span.equalString buf span "pep" then PEP
        else if Span.equalString buf span "p3p" then P3P
        else if Span.equalString buf span "opt" then Opt
        else if Span.equalString buf span "nel" then NEL
        else if Span.equalString buf span "man" then Man
        else if Span.equalString buf span "ext" then Ext
        else if Span.equalString buf span "dav" then DAV
        else if Span.equalString buf span "age" then Age
        else Other
    | 4 =>
        if Span.equalString buf span "vary" then Vary
        else if Span.equalString buf span "slug" then SLUG
        else if Span.equalString buf span "safe" then Safe
        else if Span.equalString buf span "link" then Link
        else if Span.equalString buf span "host" then Host
        else if Span.equalString buf span "from" then From
        else if Span.equalString buf span "etag" then ETag
        else if Span.equalString buf span "dpop" then DPoP
        else if Span.equalString buf span "date" then Date
        else if Span.equalString buf span "dasl" then DASL
        else if Span.equalString buf span "alpn" then ALPN
        else if Span.equalString buf span "a-im" then A_IM
        else Other
    | 5 =>
        if Span.equalString buf span "topic" then Topic
        else if Span.equalString buf span "range" then Range
        else if Span.equalString buf span "meter" then Meter
        else if Span.equalString buf span "label" then Label
        else if Span.equalString buf span "depth" then Depth
        else if Span.equalString buf span "close" then Close
        else if Span.equalString buf span "c-pep" then C_PEP
        else if Span.equalString buf span "c-opt" then C_Opt
        else if Span.equalString buf span "c-man" then C_Man
        else if Span.equalString buf span "c-ext" then C_Ext
        else if Span.equalString buf span "allow" then Allow
        else Other
    | 6 =>
        if Span.equalString buf span "sunset" then Sunset
        else if Span.equalString buf span "server" then Server
        else if Span.equalString buf span "public" then Public
        else if Span.equalString buf span "prefer" then Prefer
        else if Span.equalString buf span "pragma" then Pragma
        else if Span.equalString buf span "oscore" then OSCORE
        else if Span.equalString buf span "origin" then Origin
        else if Span.equalString buf span "expect" then Expect
        else if Span.equalString buf span "digest" then Digest
        else if Span.equalString buf span "cookie" then Cookie
        else if Span.equalString buf span "accept" then Accept
        else Other
    | 7 =>
        if Span.equalString buf span "warning" then Warning
        else if Span.equalString buf span "urgency" then Urgency
        else if Span.equalString buf span "upgrade" then Upgrade
        else if Span.equalString buf span "trailer" then Trailer
        else if Span.equalString buf span "timeout" then Timeout
        else if Span.equalString buf span "set-txn" then Set_Txn
        else if Span.equalString buf span "sec-gpc" then Sec_GPC
        else if Span.equalString buf span "refresh" then Refresh
        else if Span.equalString buf span "referer" then Referer
        else if Span.equalString buf span "ping-to" then Ping_To
        else if Span.equalString buf span "hobareg" then Hobareg
        else if Span.equalString buf span "expires" then Expires
        else if Span.equalString buf span "cookie2" then Cookie2
        else if Span.equalString buf span "alt-svc" then Alt_Svc
        else Other
    | 8 =>
        if Span.equalString buf span "protocol" then Protocol
        else if Span.equalString buf span "priority" then Priority
        else if Span.equalString buf span "position" then Position
        else if Span.equalString buf span "pep-info" then PEP_Info
        else if Span.equalString buf span "location" then Location
        else if Span.equalString buf span "if-range" then If_Range
        else if Span.equalString buf span "if-match" then If_Match
        else if Span.equalString buf span "cdn-loop" then CDN_Loop
        else if Span.equalString buf span "alt-used" then Alt_Used
        else Other
    | 9 =>
        if Span.equalString buf span "signature" then Signature
        else if Span.equalString buf span "ping-from" then Ping_From
        else if Span.equalString buf span "overwrite" then Overwrite
        else if Span.equalString buf span "negotiate" then Negotiate
        else if Span.equalString buf span "isolation" then Isolation
        else if Span.equalString buf span "forwarded" then Forwarded
        else if Span.equalString buf span "expect-ct" then Expect_CT
        else if Span.equalString buf span "accept-ch" then Accept_CH
        else Other
    | 10 =>
        if Span.equalString buf span "user-agent" then User_Agent
        else if Span.equalString buf span "tracestate" then Tracestate
        else if Span.equalString buf span "status-uri" then Status_URI
        else if Span.equalString buf span "soapaction" then SoapAction
        else if Span.equalString buf span "setprofile" then SetProfile
        else if Span.equalString buf span "set-cookie" then Set_Cookie
        else if Span.equalString buf span "pics-label" then PICS_Label
        else if Span.equalString buf span "lock-token" then Lock_Token
        else if Span.equalString buf span "keep-alive" then Keep_Alive
        else if Span.equalString buf span "getprofile" then GetProfile
        else if Span.equalString buf span "early-data" then Early_Data
        else if Span.equalString buf span "dpop-nonce" then DPoP_Nonce
        else if Span.equalString buf span "delta-base" then Delta_Base
        else if Span.equalString buf span "content-id" then Content_ID
        else if Span.equalString buf span "connection" then Connection
        else if Span.equalString buf span "c-pep-info" then C_PEP_Info
        else if Span.equalString buf span "alternates" then Alternates
        else Other
    | 11 =>
        if Span.equalString buf span "want-digest" then Want_Digest
        else if Span.equalString buf span "traceparent" then Traceparent
        else if Span.equalString buf span "set-cookie2" then Set_Cookie2
        else if Span.equalString buf span "sec-purpose" then Sec_Purpose
        else if Span.equalString buf span "retry-after" then Retry_After
        else if Span.equalString buf span "repr-digest" then Repr_Digest
        else if Span.equalString buf span "incremental" then Incremental
        else if Span.equalString buf span "destination" then Destination
        else if Span.equalString buf span "deprecation" then Deprecation
        else if Span.equalString buf span "content-md5" then Content_MD5
        else if Span.equalString buf span "cmsd-static" then CMSD_Static
        else if Span.equalString buf span "cmcd-status" then CMCD_Status
        else if Span.equalString buf span "cmcd-object" then CMCD_Object
        else if Span.equalString buf span "client-cert" then Client_Cert
        else if Span.equalString buf span "accept-post" then Accept_Post
        else Other
    | 12 =>
        if Span.equalString buf span "variant-vary" then Variant_Vary
        else if Span.equalString buf span "schedule-tag" then Schedule_Tag
        else if Span.equalString buf span "replay-nonce" then Replay_Nonce
        else if Span.equalString buf span "referer-root" then Referer_Root
        else if Span.equalString buf span "redirect-ref" then Redirect_Ref
        else if Span.equalString buf span "proxy-status" then Proxy_Status
        else if Span.equalString buf span "mime-version" then MIME_Version
        else if Span.equalString buf span "method-check" then Method_Check
        else if Span.equalString buf span "max-forwards" then Max_Forwards
        else if Span.equalString buf span "detached-jws" then Detached_JWS
        else if Span.equalString buf span "derived-from" then Derived_From
        else if Span.equalString buf span "content-type" then Content_Type
        else if Span.equalString buf span "content-base" then Content_Base
        else if Span.equalString buf span "cmsd-dynamic" then CMSD_Dynamic
        else if Span.equalString buf span "cmcd-session" then CMCD_Session
        else if Span.equalString buf span "cmcd-request" then CMCD_Request
        else if Span.equalString buf span "cache-status" then Cache_Status
        else if Span.equalString buf span "cache-groups" then Cache_Groups
        else if Span.equalString buf span "accept-query" then Accept_Query
        else if Span.equalString buf span "accept-patch" then Accept_Patch
        else Other
    | 13 =>
        if Span.equalString buf span "server-timing" then Server_Timing
        else if Span.equalString buf span "protocol-info" then Protocol_Info
        else if Span.equalString buf span "profileobject" then ProfileObject
        else if Span.equalString buf span "ordering-type" then Ordering_Type
        else if Span.equalString buf span "odata-version" then OData_Version
        else if Span.equalString buf span "link-template" then Link_Template
        else if Span.equalString buf span "last-modified" then Last_Modified
        else if Span.equalString buf span "last-event-id" then Last_Event_ID
        else if Span.equalString buf span "if-none-match" then If_None_Match
        else if Span.equalString buf span "dictionary-id" then Dictionary_ID
        else if Span.equalString buf span "default-style" then Default_Style
        else if Span.equalString buf span "content-range" then Content_Range
        else if Span.equalString buf span "cache-control" then Cache_Control
        else if Span.equalString buf span "authorization" then Authorization
        else if Span.equalString buf span "accept-ranges" then Accept_Ranges
        else Other
    | 14 =>
        if Span.equalString buf span "sec-fetch-user" then Sec_Fetch_User
        else if Span.equalString buf span "sec-fetch-site" then Sec_Fetch_Site
        else if Span.equalString buf span "sec-fetch-mode" then Sec_Fetch_Mode
        else if Span.equalString buf span "sec-fetch-dest" then Sec_Fetch_Dest
        else if Span.equalString buf span "schedule-reply" then Schedule_Reply
        else if Span.equalString buf span "proxy-features" then Proxy_Features
        else if Span.equalString buf span "protocol-query" then Protocol_Query
        else if Span.equalString buf span "odata-entityid" then OData_EntityId
        else if Span.equalString buf span "http2-settings" then HTTP2_Settings
        else if Span.equalString buf span "content-length" then Content_Length
        else if Span.equalString buf span "content-digest" then Content_Digest
        else if Span.equalString buf span "cert-not-after" then Cert_Not_After
        else if Span.equalString buf span "cal-managed-id" then Cal_Managed_ID
        else if Span.equalString buf span "access-control" then Access_Control
        else if Span.equalString buf span "accept-charset" then Accept_Charset
        else Other
    | 15 =>
        if Span.equalString buf span "x-frame-options" then X_Frame_Options
        else if Span.equalString buf span "signature-input" then Signature_Input
        else if Span.equalString buf span "security-scheme" then Security_Scheme
        else if Span.equalString buf span "referrer-policy" then Referrer_Policy
        else if Span.equalString buf span "public-key-pins" then Public_Key_Pins
        else if Span.equalString buf span "odata-isolation" then OData_Isolation
        else if Span.equalString buf span "ediint-features" then EDIINT_Features
        else if Span.equalString buf span "differential-id" then Differential_ID
        else if Span.equalString buf span "content-version" then Content_Version
        else if Span.equalString buf span "clear-site-data" then Clear_Site_Data
        else if Span.equalString buf span "cert-not-before" then Cert_Not_Before
        else if Span.equalString buf span "accept-language" then Accept_Language
        else if Span.equalString buf span "accept-features" then Accept_Features
        else if Span.equalString buf span "accept-encoding" then Accept_Encoding
        else if Span.equalString buf span "accept-datetime" then Accept_Datetime
        else Other
    | 16 =>
        if Span.equalString buf span "www-authenticate" then
          WWW_Authenticate
        else if Span.equalString buf span "want-repr-digest" then
          Want_Repr_Digest
        else if Span.equalString buf span "unencoded-digest" then
          Unencoded_Digest
        else if Span.equalString buf span "protocol-request" then
          Protocol_Request
        else if Span.equalString buf span "odata-maxversion" then
          OData_MaxVersion
        else if Span.equalString buf span "memento-datetime" then
          Memento_Datetime
        else if Span.equalString buf span "content-location" then
          Content_Location
        else if Span.equalString buf span "content-language" then
          Content_Language
        else if Span.equalString buf span "content-encoding" then
          Content_Encoding
        else if Span.equalString buf span "capsule-protocol" then
          Capsule_Protocol
        else if Span.equalString buf span "caldav-timezones" then
          CalDAV_Timezones
        else if Span.equalString buf span "accept-signature" then
          Accept_Signature
        else if Span.equalString buf span "accept-additions" then
          Accept_Additions
        else
          Other
    | 17 =>
        if Span.equalString buf span "use-as-dictionary" then
          Use_As_Dictionary
        else if Span.equalString buf span "transfer-encoding" then
          Transfer_Encoding
        else if Span.equalString buf span "surrogate-control" then
          Surrogate_Control
        else if Span.equalString buf span "sec-websocket-key" then
          Sec_WebSocket_Key
        else if Span.equalString buf span "sec-token-binding" then
          Sec_Token_Binding
        else if Span.equalString buf span "proxy-instruction" then
          Proxy_Instruction
        else if Span.equalString buf span "oslc-core-version" then
          OSLC_Core_Version
        else if Span.equalString buf span "if-modified-since" then
          If_Modified_Since
        else if Span.equalString buf span "client-cert-chain" then
          Client_Cert_Chain
        else if Span.equalString buf span "cdn-cache-control" then
          CDN_Cache_Control
        else
          Other
    | 18 =>
        if Span.equalString buf span "proxy-authenticate" then
          Proxy_Authenticate
        else if Span.equalString buf span "preference-applied" then
          Preference_Applied
        else if Span.equalString buf span "permissions-policy" then
          Permissions_Policy
        else if Span.equalString buf span "content-style-type" then
          Content_Style_Type
        else
          Other
    | 19 =>
        if Span.equalString buf span "want-content-digest" then
          Want_Content_Digest
        else if Span.equalString buf span "timing-allow-origin" then
          Timing_Allow_Origin
        else if Span.equalString buf span "reporting-endpoints" then
          Reporting_Endpoints
        else if Span.equalString buf span "proxy-authorization" then
          Proxy_Authorization
        else if Span.equalString buf span "if-unmodified-since" then
          If_Unmodified_Since
        else if Span.equalString buf span "content-script-type" then
          Content_Script_Type
        else if Span.equalString buf span "content-disposition" then
          Content_Disposition
        else if Span.equalString buf span "authentication-info" then
          Authentication_Info
        else if Span.equalString buf span "amp-cache-transform" then
          AMP_Cache_Transform
        else
          Other
    | 20 =>
        if Span.equalString buf span "surrogate-capability" then
          Surrogate_Capability
        else if Span.equalString buf span "sec-websocket-accept" then
          Sec_WebSocket_Accept
        else if Span.equalString buf span "repeatability-result" then
          Repeatability_Result
        else if Span.equalString buf span "origin-agent-cluster" then
          Origin_Agent_Cluster
        else if Span.equalString buf span "method-check-expires" then
          Method_Check_Expires
        else if Span.equalString buf span "available-dictionary" then
          Available_Dictionary
        else
          Other
    | 21 =>
        if Span.equalString buf span "want-unencoded-digest" then
          Want_Unencoded_Digest
        else if Span.equalString buf span "sec-websocket-version" then
          Sec_WebSocket_Version
        else if Span.equalString buf span "if-schedule-tag-match" then
          If_Schedule_Tag_Match
        else if Span.equalString buf span "configuration-context" then
          Configuration_Context
        else if Span.equalString buf span "concealed-auth-export" then
          Concealed_Auth_Export
        else if Span.equalString buf span "apply-to-redirect-ref" then
          Apply_To_Redirect_Ref
        else
          Other
    | 22 =>
        if Span.equalString buf span "x-content-type-options" then
          X_Content_Type_Options
        else if Span.equalString buf span "sec-websocket-protocol" then
          Sec_WebSocket_Protocol
        else if Span.equalString buf span "authentication-control" then
          Authentication_Control
        else if Span.equalString buf span "access-control-max-age" then
          Access_Control_Max_Age
        else
          Other
    | 23 =>
        if Span.equalString buf span "repeatability-client-id" then
          Repeatability_Client_ID
        else if Span.equalString buf span "cta-common-access-token" then
          CTA_Common_Access_Token
        else if Span.equalString buf span "content-security-policy" then
          Content_Security_Policy
        else if Span.equalString buf span "activate-storage-access" then
          Activate_Storage_Access
        else
          Other
    | 24 =>
        if Span.equalString buf span "sec-websocket-extensions" then
          Sec_WebSocket_Extensions
        else if Span.equalString buf span "sec-fetch-storage-access" then
          Sec_Fetch_Storage_Access
        else if Span.equalString buf span "repeatability-request-id" then
          Repeatability_Request_ID
        else if Span.equalString buf span "repeatability-first-sent" then
          Repeatability_First_Sent
        else if Span.equalString buf span "cache-group-invalidation" then
          Cache_Group_Invalidation
        else
          Other
    | 25 =>
        if Span.equalString buf span "strict-transport-security" then
          Strict_Transport_Security
        else if Span.equalString buf span "proxy-authentication-info" then
          Proxy_Authentication_Info
        else if Span.equalString buf span "optional-www-authenticate" then
          Optional_WWW_Authenticate
        else
          Other
    | 26 =>
        if Span.equalString buf span "cross-origin-opener-policy" then
          Cross_Origin_Opener_Policy
        else
          Other
    | 27 =>
        if Span.equalString buf span "public-key-pins-report-only" then
          Public_Key_Pins_Report_Only
        else if Span.equalString buf span "access-control-allow-origin" then
          Access_Control_Allow_Origin
        else
          Other
    | 28 =>
        if Span.equalString buf span "cross-origin-resource-policy" then
          Cross_Origin_Resource_Policy
        else if Span.equalString buf span "cross-origin-embedder-policy" then
          Cross_Origin_Embedder_Policy
        else if Span.equalString buf span "access-control-allow-methods" then
          Access_Control_Allow_Methods
        else if Span.equalString buf span "access-control-allow-headers" then
          Access_Control_Allow_Headers
        else
          Other
    | 29 =>
        if Span.equalString buf span "access-control-request-method" then
          Access_Control_Request_Method
        else if Span.equalString buf span "access-control-expose-headers" then
          Access_Control_Expose_Headers
        else
          Other
    | 30 =>
        if Span.equalString buf span "access-control-request-headers" then
          Access_Control_Request_Headers
        else
          Other
    | 32 =>
        if Span.equalString buf span "access-control-allow-credentials" then
          Access_Control_Allow_Credentials
        else
          Other
    | 33 =>
        if Span.equalString buf span "include-referred-token-binding-id" then
          Include_Referred_Token_Binding_ID
        else
          Other
    | 35 =>
        if Span.equalString buf span "content-security-policy-report-only" then
          Content_Security_Policy_Report_Only
        else
          Other
    | 38 =>
        if Span.equalString buf span "cross-origin-opener-policy-report-only" then
          Cross_Origin_Opener_Policy_Report_Only
        else
          Other
    | 40 =>
        if Span.equalString buf span "cross-origin-embedder-policy-report-only" then
          Cross_Origin_Embedder_Policy_Report_Only
        else
          Other
    | _ => Other
end