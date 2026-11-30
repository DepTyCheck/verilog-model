-- Seed: 15464868138448145167,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity wvts is
  port (oxmzj : in std_logic_vector(1 downto 4); xyjgmb : in integer);
end wvts;

architecture b of wvts is
  
begin
  
end b;

entity d is
  port (xcr : out real; pjiafsy : inout time);
end d;

library ieee;
use ieee.std_logic_1164.all;

architecture lobdk of d is
  signal gstwusxxx : integer;
  signal xqrj : std_logic_vector(1 downto 4);
begin
  lkyjj : entity work.wvts
    port map (oxmzj => xqrj, xyjgmb => gstwusxxx);
  
  -- Multi-driven assignments
  xqrj <= (others => '0');
  xqrj <= xqrj;
end lobdk;

library ieee;
use ieee.std_logic_1164.all;

entity lfyegvr is
  port (nbzotfu : in integer; madbtc : linkage std_logic_vector(2 to 1); tynrjvlnm : linkage integer);
end lfyegvr;

architecture ljqgqwy of lfyegvr is
  
begin
  
end ljqgqwy;

library ieee;
use ieee.std_logic_1164.all;

entity yqpweyo is
  port (lek : inout std_logic; drudeujzit : buffer real; ngddnuagz : linkage integer; bpvwjpxkn : linkage integer);
end yqpweyo;

library ieee;
use ieee.std_logic_1164.all;

architecture tbwitm of yqpweyo is
  signal nqlzmx : time;
  signal yifye : time;
  signal zjz : real;
  signal j : std_logic_vector(1 downto 4);
  signal scwwml : integer;
begin
  fsatwfxs : entity work.lfyegvr
    port map (nbzotfu => scwwml, madbtc => j, tynrjvlnm => bpvwjpxkn);
  nbcket : entity work.d
    port map (xcr => zjz, pjiafsy => yifye);
  hlbur : entity work.wvts
    port map (oxmzj => j, xyjgmb => scwwml);
  mf : entity work.d
    port map (xcr => drudeujzit, pjiafsy => nqlzmx);
  
  -- Multi-driven assignments
  lek <= lek;
end tbwitm;



-- Seed after: 15945614013766783585,14900487057628503029
