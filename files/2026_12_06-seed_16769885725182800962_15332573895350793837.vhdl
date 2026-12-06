-- Seed: 16769885725182800962,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity ziexwsd is
  port (us : buffer string(3 to 3); jnrialqihg : buffer string(4 to 5); ms : buffer integer; e : out std_logic);
end ziexwsd;

architecture egkh of ziexwsd is
  
begin
  -- Single-driven assignments
  ms <= 8#3733#;
  
  -- Multi-driven assignments
  e <= e;
end egkh;

entity evpbudv is
  port (gkhnsedjw : buffer character; gwnliyh : inout string(1 downto 2));
end evpbudv;

architecture f of evpbudv is
  
begin
  -- Single-driven assignments
  gwnliyh <= (others => ' ');
  gkhnsedjw <= 'i';
end f;

library ieee;
use ieee.std_logic_1164.all;

entity xjiaif is
  port (wgikeoe : inout integer; xchj : inout time; fdryhlx : buffer std_logic_vector(0 to 2); pmhjsshv : out std_logic);
end xjiaif;

library ieee;
use ieee.std_logic_1164.all;

architecture nlnm of xjiaif is
  signal zjug : string(1 downto 2);
  signal ycdao : character;
  signal lqewywuukv : string(1 downto 2);
  signal fnll : character;
  signal qxc : std_logic;
  signal zvucjxt : string(4 to 5);
  signal lzdl : string(3 to 3);
begin
  cnu : entity work.ziexwsd
    port map (us => lzdl, jnrialqihg => zvucjxt, ms => wgikeoe, e => qxc);
  plznmrk : entity work.evpbudv
    port map (gkhnsedjw => fnll, gwnliyh => lqewywuukv);
  qbxdgwlsu : entity work.evpbudv
    port map (gkhnsedjw => ycdao, gwnliyh => zjug);
  
  -- Single-driven assignments
  xchj <= 1 hr;
  
  -- Multi-driven assignments
  pmhjsshv <= qxc;
  qxc <= pmhjsshv;
  pmhjsshv <= '-';
end nlnm;



-- Seed after: 2253157355732134959,15332573895350793837
