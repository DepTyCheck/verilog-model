-- Seed: 12803719391947608128,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity iy is
  port (zaxyk : in time; g : buffer std_logic);
end iy;

architecture jxqloznkdk of iy is
  
begin
  
end jxqloznkdk;

library ieee;
use ieee.std_logic_1164.all;

entity eh is
  port (wjmn : inout integer; epcrhcub : out time; yzcghznv : in std_logic_vector(4 downto 2));
end eh;

library ieee;
use ieee.std_logic_1164.all;

architecture kzedmb of eh is
  signal dajpjloyp : std_logic;
  signal qmewdjxn : std_logic;
  signal pqlhjhw : std_logic;
  signal tyhhtn : time;
begin
  dwovhbfypz : entity work.iy
    port map (zaxyk => tyhhtn, g => pqlhjhw);
  mytfvtzq : entity work.iy
    port map (zaxyk => epcrhcub, g => pqlhjhw);
  osfzgjw : entity work.iy
    port map (zaxyk => tyhhtn, g => qmewdjxn);
  nf : entity work.iy
    port map (zaxyk => tyhhtn, g => dajpjloyp);
  
  -- Single-driven assignments
  wjmn <= wjmn;
  tyhhtn <= epcrhcub;
  epcrhcub <= epcrhcub;
  
  -- Multi-driven assignments
  qmewdjxn <= pqlhjhw;
  pqlhjhw <= dajpjloyp;
end kzedmb;



-- Seed after: 4646602403795146796,2259663154338362583
