-- Seed: 2868955858748450084,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity kmuucl is
  port (zatjivmpyt : buffer std_logic; kmwzxgts : buffer integer);
end kmuucl;

architecture ejmzmd of kmuucl is
  
begin
  -- Single-driven assignments
  kmwzxgts <= 4_0_1_2;
end ejmzmd;

entity dzh is
  port (tadtgujxj : buffer integer; gujoy : buffer real; xhho : buffer boolean);
end dzh;

library ieee;
use ieee.std_logic_1164.all;

architecture iicfqixpv of dzh is
  signal rhxpps : integer;
  signal yumjdj : integer;
  signal iyzi : integer;
  signal mpmudwlkjs : std_logic;
begin
  evv : entity work.kmuucl
    port map (zatjivmpyt => mpmudwlkjs, kmwzxgts => iyzi);
  sqs : entity work.kmuucl
    port map (zatjivmpyt => mpmudwlkjs, kmwzxgts => yumjdj);
  kqpi : entity work.kmuucl
    port map (zatjivmpyt => mpmudwlkjs, kmwzxgts => rhxpps);
  wczkukxr : entity work.kmuucl
    port map (zatjivmpyt => mpmudwlkjs, kmwzxgts => tadtgujxj);
  
  -- Single-driven assignments
  xhho <= TRUE;
  
  -- Multi-driven assignments
  mpmudwlkjs <= mpmudwlkjs;
  mpmudwlkjs <= '-';
  mpmudwlkjs <= 'U';
  mpmudwlkjs <= 'U';
end iicfqixpv;



-- Seed after: 13598757794801070149,14000770986744136287
