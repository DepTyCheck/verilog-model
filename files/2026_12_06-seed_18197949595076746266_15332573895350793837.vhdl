-- Seed: 18197949595076746266,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity tpmnex is
  port (ameqvwrch : in time_vector(3 to 4); pwgdydx : buffer real; nywkdbzhgb : in std_logic);
end tpmnex;

architecture ibulh of tpmnex is
  
begin
  
end ibulh;

library ieee;
use ieee.std_logic_1164.all;

entity rmqjfcwl is
  port ( lkp : in bit_vector(2 to 1)
  ; polakinpwr : buffer std_logic_vector(3 to 3)
  ; pxumzh : linkage string(5 to 1)
  ; genshdmhk : in real_vector(1 downto 0)
  );
end rmqjfcwl;

library ieee;
use ieee.std_logic_1164.all;

architecture hmksii of rmqjfcwl is
  signal yt : std_logic;
  signal mr : real;
  signal drubcfxh : std_logic;
  signal bcz : real;
  signal hmplynzinf : time_vector(3 to 4);
begin
  jvrsxy : entity work.tpmnex
    port map (ameqvwrch => hmplynzinf, pwgdydx => bcz, nywkdbzhgb => drubcfxh);
  djxigkgys : entity work.tpmnex
    port map (ameqvwrch => hmplynzinf, pwgdydx => mr, nywkdbzhgb => yt);
  
  -- Single-driven assignments
  hmplynzinf <= (3 sec, 0_3_3.2412 us);
  
  -- Multi-driven assignments
  yt <= drubcfxh;
  polakinpwr <= "U";
  drubcfxh <= drubcfxh;
end hmksii;



-- Seed after: 14260870896207946356,15332573895350793837
