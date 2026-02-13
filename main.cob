       identification division.
       program-id. ToFreud.
       data division.
      
       linkage section.
       01  sntnce.
           05  sLength     pic 9(3).
           05  sChar       pic a occurs 0 to 200 times 
                                 depending on sLength.
       01  result.
           05  resLength   pic 9(3).
           05  resChar     pic a occurs 0 to 199 times 
                                 depending on resLength.
      
      01 FreudHears  pic x(3) values 'sex'.
      
      01 i pic 999.
      01 j pic 999.
      01 z pic 999.
      
       procedure division using sntnce result.
      
            
       perform varying i from 1 by 1 until  sLength > i 
        if ((sChar(i) = "s") or (sChar(i) = "S")) then
          j = i + 1
          if ((sChar(j) = "e") or (sChar(j) = "E")) then
          z = j + 1
          if ((sChar(z) = "x") or (sChar(z) = "X")) then
            compute resLength = resLength + 1
            resChar(resLength) = 's'
            compute resLength = resLength + 1 
            resChar(resLength) = 'e'
            compute resLength = resLength + 1
            resChar(resLength) = 'x'
            compute resLength = resLength + 1
            resChar(resLength) = ' '
         end-if
       end-if
       end-if
           
       end-perform
      
       initialize result

       perform 
          goback.
       end program ToFreud.
