-- Seed: 16902714811391202617,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity rt is
  port (pvuvffyrw : inout std_logic_vector(1 to 0); kfwises : inout std_logic; hcwipfizh : linkage std_logic; wlia : linkage time);
end rt;

architecture f of rt is
  
begin
  -- Multi-driven assignments
  pvuvffyrw <= pvuvffyrw;
  kfwises <= 'Z';
  kfwises <= kfwises;
  kfwises <= '0';
end f;

entity o is
  port (bzqwu : linkage time; jaqjzdy : linkage integer);
end o;

library ieee;
use ieee.std_logic_1164.all;

architecture td of o is
  signal drkqo : time;
  signal tymldzsr : std_logic;
  signal evmqpa : std_logic_vector(1 to 0);
  signal gjcipkgfyb : std_logic;
  signal b : std_logic;
  signal yh : std_logic_vector(1 to 0);
begin
  wndfm : entity work.rt
    port map (pvuvffyrw => yh, kfwises => b, hcwipfizh => gjcipkgfyb, wlia => bzqwu);
  syxjb : entity work.rt
    port map (pvuvffyrw => evmqpa, kfwises => b, hcwipfizh => tymldzsr, wlia => drkqo);
  
  -- Multi-driven assignments
  yh <= (others => '0');
end td;

entity ukb is
  port (ntco : inout time);
end ukb;

library ieee;
use ieee.std_logic_1164.all;

architecture qr of ukb is
  signal xom : time;
  signal roha : std_logic;
  signal ewp : integer;
  signal wnwiig : time;
  signal qyhdumiojk : std_logic;
  signal fmmnlqoq : std_logic_vector(1 to 0);
begin
  qjckwjs : entity work.rt
    port map (pvuvffyrw => fmmnlqoq, kfwises => qyhdumiojk, hcwipfizh => qyhdumiojk, wlia => wnwiig);
  almudodq : entity work.o
    port map (bzqwu => ntco, jaqjzdy => ewp);
  ykg : entity work.rt
    port map (pvuvffyrw => fmmnlqoq, kfwises => roha, hcwipfizh => qyhdumiojk, wlia => xom);
  
  -- Multi-driven assignments
  roha <= 'L';
  roha <= qyhdumiojk;
  roha <= 'W';
end qr;



-- Seed after: 7186622492321058477,3863183390627224675
