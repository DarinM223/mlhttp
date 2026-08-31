structure Headers = struct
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

fun fromSpan buf (span : Span.t) = case #len span of
1 =>
if Span.equalString buf span "*" then Wildcard
else Other
| 2 =>
if Span.equalString buf span "TE" then TE
else if Span.equalString buf span "IM" then IM
else if Span.equalString buf span "If" then If
else Other
| 3 =>
if Span.equalString buf span "Via" then Via
else if Span.equalString buf span "URI" then URI
else if Span.equalString buf span "TTL" then TTL
else if Span.equalString buf span "TCN" then TCN
else if Span.equalString buf span "PEP" then PEP
else if Span.equalString buf span "P3P" then P3P
else if Span.equalString buf span "Opt" then Opt
else if Span.equalString buf span "NEL" then NEL
else if Span.equalString buf span "Man" then Man
else if Span.equalString buf span "Ext" then Ext
else if Span.equalString buf span "DAV" then DAV
else if Span.equalString buf span "Age" then Age
else Other
| 4 =>
if Span.equalString buf span "Vary" then Vary
else if Span.equalString buf span "SLUG" then SLUG
else if Span.equalString buf span "Safe" then Safe
else if Span.equalString buf span "Link" then Link
else if Span.equalString buf span "Host" then Host
else if Span.equalString buf span "From" then From
else if Span.equalString buf span "ETag" then ETag
else if Span.equalString buf span "DPoP" then DPoP
else if Span.equalString buf span "Date" then Date
else if Span.equalString buf span "DASL" then DASL
else if Span.equalString buf span "ALPN" then ALPN
else if Span.equalString buf span "A-IM" then A_IM
else Other
| 5 =>
if Span.equalString buf span "Topic" then Topic
else if Span.equalString buf span "Range" then Range
else if Span.equalString buf span "Meter" then Meter
else if Span.equalString buf span "Label" then Label
else if Span.equalString buf span "Depth" then Depth
else if Span.equalString buf span "Close" then Close
else if Span.equalString buf span "C-PEP" then C_PEP
else if Span.equalString buf span "C-Opt" then C_Opt
else if Span.equalString buf span "C-Man" then C_Man
else if Span.equalString buf span "C-Ext" then C_Ext
else if Span.equalString buf span "Allow" then Allow
else Other
| 6 =>
if Span.equalString buf span "Sunset" then Sunset
else if Span.equalString buf span "Server" then Server
else if Span.equalString buf span "Public" then Public
else if Span.equalString buf span "Prefer" then Prefer
else if Span.equalString buf span "Pragma" then Pragma
else if Span.equalString buf span "OSCORE" then OSCORE
else if Span.equalString buf span "Origin" then Origin
else if Span.equalString buf span "Expect" then Expect
else if Span.equalString buf span "Digest" then Digest
else if Span.equalString buf span "Cookie" then Cookie
else if Span.equalString buf span "Accept" then Accept
else Other
| 7 =>
if Span.equalString buf span "Warning" then Warning
else if Span.equalString buf span "Urgency" then Urgency
else if Span.equalString buf span "Upgrade" then Upgrade
else if Span.equalString buf span "Trailer" then Trailer
else if Span.equalString buf span "Timeout" then Timeout
else if Span.equalString buf span "Set-Txn" then Set_Txn
else if Span.equalString buf span "Sec-GPC" then Sec_GPC
else if Span.equalString buf span "Refresh" then Refresh
else if Span.equalString buf span "Referer" then Referer
else if Span.equalString buf span "Ping-To" then Ping_To
else if Span.equalString buf span "Hobareg" then Hobareg
else if Span.equalString buf span "Expires" then Expires
else if Span.equalString buf span "Cookie2" then Cookie2
else if Span.equalString buf span "Alt-Svc" then Alt_Svc
else Other
| 8 =>
if Span.equalString buf span "Protocol" then Protocol
else if Span.equalString buf span "Priority" then Priority
else if Span.equalString buf span "Position" then Position
else if Span.equalString buf span "PEP-Info" then PEP_Info
else if Span.equalString buf span "Location" then Location
else if Span.equalString buf span "If-Range" then If_Range
else if Span.equalString buf span "If-Match" then If_Match
else if Span.equalString buf span "CDN-Loop" then CDN_Loop
else if Span.equalString buf span "Alt-Used" then Alt_Used
else Other
| 9 =>
if Span.equalString buf span "Signature" then Signature
else if Span.equalString buf span "Ping-From" then Ping_From
else if Span.equalString buf span "Overwrite" then Overwrite
else if Span.equalString buf span "Negotiate" then Negotiate
else if Span.equalString buf span "Isolation" then Isolation
else if Span.equalString buf span "Forwarded" then Forwarded
else if Span.equalString buf span "Expect-CT" then Expect_CT
else if Span.equalString buf span "Accept-CH" then Accept_CH
else Other
| 10 =>
if Span.equalString buf span "User-Agent" then User_Agent
else if Span.equalString buf span "Tracestate" then Tracestate
else if Span.equalString buf span "Status-URI" then Status_URI
else if Span.equalString buf span "SoapAction" then SoapAction
else if Span.equalString buf span "SetProfile" then SetProfile
else if Span.equalString buf span "Set-Cookie" then Set_Cookie
else if Span.equalString buf span "PICS-Label" then PICS_Label
else if Span.equalString buf span "Lock-Token" then Lock_Token
else if Span.equalString buf span "Keep-Alive" then Keep_Alive
else if Span.equalString buf span "GetProfile" then GetProfile
else if Span.equalString buf span "Early-Data" then Early_Data
else if Span.equalString buf span "DPoP-Nonce" then DPoP_Nonce
else if Span.equalString buf span "Delta-Base" then Delta_Base
else if Span.equalString buf span "Content-ID" then Content_ID
else if Span.equalString buf span "Connection" then Connection
else if Span.equalString buf span "C-PEP-Info" then C_PEP_Info
else if Span.equalString buf span "Alternates" then Alternates
else Other
| 11 =>
if Span.equalString buf span "Want-Digest" then Want_Digest
else if Span.equalString buf span "Traceparent" then Traceparent
else if Span.equalString buf span "Set-Cookie2" then Set_Cookie2
else if Span.equalString buf span "Sec-Purpose" then Sec_Purpose
else if Span.equalString buf span "Retry-After" then Retry_After
else if Span.equalString buf span "Repr-Digest" then Repr_Digest
else if Span.equalString buf span "Incremental" then Incremental
else if Span.equalString buf span "Destination" then Destination
else if Span.equalString buf span "Deprecation" then Deprecation
else if Span.equalString buf span "Content-MD5" then Content_MD5
else if Span.equalString buf span "CMSD-Static" then CMSD_Static
else if Span.equalString buf span "CMCD-Status" then CMCD_Status
else if Span.equalString buf span "CMCD-Object" then CMCD_Object
else if Span.equalString buf span "Client-Cert" then Client_Cert
else if Span.equalString buf span "Accept-Post" then Accept_Post
else Other
| 12 =>
if Span.equalString buf span "Variant-Vary" then Variant_Vary
else if Span.equalString buf span "Schedule-Tag" then Schedule_Tag
else if Span.equalString buf span "Replay-Nonce" then Replay_Nonce
else if Span.equalString buf span "Referer-Root" then Referer_Root
else if Span.equalString buf span "Redirect-Ref" then Redirect_Ref
else if Span.equalString buf span "Proxy-Status" then Proxy_Status
else if Span.equalString buf span "MIME-Version" then MIME_Version
else if Span.equalString buf span "Method-Check" then Method_Check
else if Span.equalString buf span "Max-Forwards" then Max_Forwards
else if Span.equalString buf span "Detached-JWS" then Detached_JWS
else if Span.equalString buf span "Derived-From" then Derived_From
else if Span.equalString buf span "Content-Type" then Content_Type
else if Span.equalString buf span "Content-Base" then Content_Base
else if Span.equalString buf span "CMSD-Dynamic" then CMSD_Dynamic
else if Span.equalString buf span "CMCD-Session" then CMCD_Session
else if Span.equalString buf span "CMCD-Request" then CMCD_Request
else if Span.equalString buf span "Cache-Status" then Cache_Status
else if Span.equalString buf span "Cache-Groups" then Cache_Groups
else if Span.equalString buf span "Accept-Query" then Accept_Query
else if Span.equalString buf span "Accept-Patch" then Accept_Patch
else Other
| 13 =>
if Span.equalString buf span "Server-Timing" then Server_Timing
else if Span.equalString buf span "Protocol-Info" then Protocol_Info
else if Span.equalString buf span "ProfileObject" then ProfileObject
else if Span.equalString buf span "Ordering-Type" then Ordering_Type
else if Span.equalString buf span "OData-Version" then OData_Version
else if Span.equalString buf span "Link-Template" then Link_Template
else if Span.equalString buf span "Last-Modified" then Last_Modified
else if Span.equalString buf span "Last-Event-ID" then Last_Event_ID
else if Span.equalString buf span "If-None-Match" then If_None_Match
else if Span.equalString buf span "Dictionary-ID" then Dictionary_ID
else if Span.equalString buf span "Default-Style" then Default_Style
else if Span.equalString buf span "Content-Range" then Content_Range
else if Span.equalString buf span "Cache-Control" then Cache_Control
else if Span.equalString buf span "Authorization" then Authorization
else if Span.equalString buf span "Accept-Ranges" then Accept_Ranges
else Other
| 14 =>
if Span.equalString buf span "Sec-Fetch-User" then Sec_Fetch_User
else if Span.equalString buf span "Sec-Fetch-Site" then Sec_Fetch_Site
else if Span.equalString buf span "Sec-Fetch-Mode" then Sec_Fetch_Mode
else if Span.equalString buf span "Sec-Fetch-Dest" then Sec_Fetch_Dest
else if Span.equalString buf span "Schedule-Reply" then Schedule_Reply
else if Span.equalString buf span "Proxy-Features" then Proxy_Features
else if Span.equalString buf span "Protocol-Query" then Protocol_Query
else if Span.equalString buf span "OData-EntityId" then OData_EntityId
else if Span.equalString buf span "HTTP2-Settings" then HTTP2_Settings
else if Span.equalString buf span "Content-Length" then Content_Length
else if Span.equalString buf span "Content-Digest" then Content_Digest
else if Span.equalString buf span "Cert-Not-After" then Cert_Not_After
else if Span.equalString buf span "Cal-Managed-ID" then Cal_Managed_ID
else if Span.equalString buf span "Access-Control" then Access_Control
else if Span.equalString buf span "Accept-Charset" then Accept_Charset
else Other
| 15 =>
if Span.equalString buf span "X-Frame-Options" then X_Frame_Options
else if Span.equalString buf span "Signature-Input" then Signature_Input
else if Span.equalString buf span "Security-Scheme" then Security_Scheme
else if Span.equalString buf span "Referrer-Policy" then Referrer_Policy
else if Span.equalString buf span "Public-Key-Pins" then Public_Key_Pins
else if Span.equalString buf span "OData-Isolation" then OData_Isolation
else if Span.equalString buf span "EDIINT-Features" then EDIINT_Features
else if Span.equalString buf span "Differential-ID" then Differential_ID
else if Span.equalString buf span "Content-Version" then Content_Version
else if Span.equalString buf span "Clear-Site-Data" then Clear_Site_Data
else if Span.equalString buf span "Cert-Not-Before" then Cert_Not_Before
else if Span.equalString buf span "Accept-Language" then Accept_Language
else if Span.equalString buf span "Accept-Features" then Accept_Features
else if Span.equalString buf span "Accept-Encoding" then Accept_Encoding
else if Span.equalString buf span "Accept-Datetime" then Accept_Datetime
else Other
| 16 =>
if Span.equalString buf span "WWW-Authenticate" then WWW_Authenticate
else if Span.equalString buf span "Want-Repr-Digest" then Want_Repr_Digest
else if Span.equalString buf span "Unencoded-Digest" then Unencoded_Digest
else if Span.equalString buf span "Protocol-Request" then Protocol_Request
else if Span.equalString buf span "OData-MaxVersion" then OData_MaxVersion
else if Span.equalString buf span "Memento-Datetime" then Memento_Datetime
else if Span.equalString buf span "Content-Location" then Content_Location
else if Span.equalString buf span "Content-Language" then Content_Language
else if Span.equalString buf span "Content-Encoding" then Content_Encoding
else if Span.equalString buf span "Capsule-Protocol" then Capsule_Protocol
else if Span.equalString buf span "CalDAV-Timezones" then CalDAV_Timezones
else if Span.equalString buf span "Accept-Signature" then Accept_Signature
else if Span.equalString buf span "Accept-Additions" then Accept_Additions
else Other
| 17 =>
if Span.equalString buf span "Use-As-Dictionary" then Use_As_Dictionary
else if Span.equalString buf span "Transfer-Encoding" then Transfer_Encoding
else if Span.equalString buf span "Surrogate-Control" then Surrogate_Control
else if Span.equalString buf span "Sec-WebSocket-Key" then Sec_WebSocket_Key
else if Span.equalString buf span "Sec-Token-Binding" then Sec_Token_Binding
else if Span.equalString buf span "Proxy-Instruction" then Proxy_Instruction
else if Span.equalString buf span "OSLC-Core-Version" then OSLC_Core_Version
else if Span.equalString buf span "If-Modified-Since" then If_Modified_Since
else if Span.equalString buf span "Client-Cert-Chain" then Client_Cert_Chain
else if Span.equalString buf span "CDN-Cache-Control" then CDN_Cache_Control
else Other
| 18 =>
if Span.equalString buf span "Proxy-Authenticate" then Proxy_Authenticate
else if Span.equalString buf span "Preference-Applied" then Preference_Applied
else if Span.equalString buf span "Permissions-Policy" then Permissions_Policy
else if Span.equalString buf span "Content-Style-Type" then Content_Style_Type
else Other
| 19 =>
if Span.equalString buf span "Want-Content-Digest" then Want_Content_Digest
else if Span.equalString buf span "Timing-Allow-Origin" then Timing_Allow_Origin
else if Span.equalString buf span "Reporting-Endpoints" then Reporting_Endpoints
else if Span.equalString buf span "Proxy-Authorization" then Proxy_Authorization
else if Span.equalString buf span "If-Unmodified-Since" then If_Unmodified_Since
else if Span.equalString buf span "Content-Script-Type" then Content_Script_Type
else if Span.equalString buf span "Content-Disposition" then Content_Disposition
else if Span.equalString buf span "Authentication-Info" then Authentication_Info
else if Span.equalString buf span "AMP-Cache-Transform" then AMP_Cache_Transform
else Other
| 20 =>
if Span.equalString buf span "Surrogate-Capability" then Surrogate_Capability
else if Span.equalString buf span "Sec-WebSocket-Accept" then Sec_WebSocket_Accept
else if Span.equalString buf span "Repeatability-Result" then Repeatability_Result
else if Span.equalString buf span "Origin-Agent-Cluster" then Origin_Agent_Cluster
else if Span.equalString buf span "Method-Check-Expires" then Method_Check_Expires
else if Span.equalString buf span "Available-Dictionary" then Available_Dictionary
else Other
| 21 =>
if Span.equalString buf span "Want-Unencoded-Digest" then Want_Unencoded_Digest
else if Span.equalString buf span "Sec-WebSocket-Version" then Sec_WebSocket_Version
else if Span.equalString buf span "If-Schedule-Tag-Match" then If_Schedule_Tag_Match
else if Span.equalString buf span "Configuration-Context" then Configuration_Context
else if Span.equalString buf span "Concealed-Auth-Export" then Concealed_Auth_Export
else if Span.equalString buf span "Apply-To-Redirect-Ref" then Apply_To_Redirect_Ref
else Other
| 22 =>
if Span.equalString buf span "X-Content-Type-Options" then X_Content_Type_Options
else if Span.equalString buf span "Sec-WebSocket-Protocol" then Sec_WebSocket_Protocol
else if Span.equalString buf span "Authentication-Control" then Authentication_Control
else if Span.equalString buf span "Access-Control-Max-Age" then Access_Control_Max_Age
else Other
| 23 =>
if Span.equalString buf span "Repeatability-Client-ID" then Repeatability_Client_ID
else if Span.equalString buf span "CTA-Common-Access-Token" then CTA_Common_Access_Token
else if Span.equalString buf span "Content-Security-Policy" then Content_Security_Policy
else if Span.equalString buf span "Activate-Storage-Access" then Activate_Storage_Access
else Other
| 24 =>
if Span.equalString buf span "Sec-WebSocket-Extensions" then Sec_WebSocket_Extensions
else if Span.equalString buf span "Sec-Fetch-Storage-Access" then Sec_Fetch_Storage_Access
else if Span.equalString buf span "Repeatability-Request-ID" then Repeatability_Request_ID
else if Span.equalString buf span "Repeatability-First-Sent" then Repeatability_First_Sent
else if Span.equalString buf span "Cache-Group-Invalidation" then Cache_Group_Invalidation
else Other
| 25 =>
if Span.equalString buf span "Strict-Transport-Security" then Strict_Transport_Security
else if Span.equalString buf span "Proxy-Authentication-Info" then Proxy_Authentication_Info
else if Span.equalString buf span "Optional-WWW-Authenticate" then Optional_WWW_Authenticate
else Other
| 26 =>
if Span.equalString buf span "Cross-Origin-Opener-Policy" then Cross_Origin_Opener_Policy
else Other
| 27 =>
if Span.equalString buf span "Public-Key-Pins-Report-Only" then Public_Key_Pins_Report_Only
else if Span.equalString buf span "Access-Control-Allow-Origin" then Access_Control_Allow_Origin
else Other
| 28 =>
if Span.equalString buf span "Cross-Origin-Resource-Policy" then Cross_Origin_Resource_Policy
else if Span.equalString buf span "Cross-Origin-Embedder-Policy" then Cross_Origin_Embedder_Policy
else if Span.equalString buf span "Access-Control-Allow-Methods" then Access_Control_Allow_Methods
else if Span.equalString buf span "Access-Control-Allow-Headers" then Access_Control_Allow_Headers
else Other
| 29 =>
if Span.equalString buf span "Access-Control-Request-Method" then Access_Control_Request_Method
else if Span.equalString buf span "Access-Control-Expose-Headers" then Access_Control_Expose_Headers
else Other
| 30 =>
if Span.equalString buf span "Access-Control-Request-Headers" then Access_Control_Request_Headers
else Other
| 32 =>
if Span.equalString buf span "Access-Control-Allow-Credentials" then Access_Control_Allow_Credentials
else Other
| 33 =>
if Span.equalString buf span "Include-Referred-Token-Binding-ID" then Include_Referred_Token_Binding_ID
else Other
| 35 =>
if Span.equalString buf span "Content-Security-Policy-Report-Only" then Content_Security_Policy_Report_Only
else Other
| 38 =>
if Span.equalString buf span "Cross-Origin-Opener-Policy-Report-Only" then Cross_Origin_Opener_Policy_Report_Only
else Other
| 40 =>
if Span.equalString buf span "Cross-Origin-Embedder-Policy-Report-Only" then Cross_Origin_Embedder_Policy_Report_Only
else Other
| _ => Other
end
