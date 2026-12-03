Source parameters: the alias completes the columns every accepted relation has, the
source parameter is listed among the parameters, and a source parameter nothing fits is a diagnostic:

  $ ../ask.exe q.sql diags hover:'@source AS s WHERE' complete:'s.na'
  ### diags
  9:22-9:29 no relation is compatible with source parameter @source
    users: missing attribute : missing
    drafts: missing attribute : missing
    logs: missing attribute : missing
  ### hover:@source AS s WHERE
  6:25-6:32
  ```sql
  @source — source  
  ```
  ### complete:s.na
  replace 6:13-6:14
  id  Int — s
  name  Text? — s
  s  source — 2 columns
  any_value  function
  avg  function
  coalesce  function
  concat  function
  concat_ws  function
  count  function
  current_date  function
  current_time  function
  current_timestamp  function

A table of a subquery named as the source parameter hides it there:

  $ ../ask.exe q.sql complete:'s.ms' | sed -n 2,4p
  replace 12:74-12:75
  msg  Text — logs
  logs  source — 1 columns

A subquery named as the source parameter hides it as well:

  $ ../ask.exe q.sql complete:"s.msg <> ''" | sed -n 2,4p
  replace 15:92-15:93
  msg  Text — s
  s  source — 1 columns

The same alias can refer to different source parameters in sibling subqueries:

  $ ../ask.exe q.sql complete-fields:'s.name FROM @people' complete-fields:'s.msg FROM @messages'
  ### complete-fields:s.name FROM @people
  replace 17:22-17:23
  id  Int — s
  name  Text? — s
  ### complete-fields:s.msg FROM @messages
  replace 18:22-18:23
  msg  Text — s
