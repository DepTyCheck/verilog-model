-- Seed: 6032086946394090421,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity ppbucbs is
  port (desflsh : out std_logic; ymwg : buffer real; dxz : in std_logic_vector(0 downto 1));
end ppbucbs;

architecture isiau of ppbucbs is
  
begin
  -- Single-driven assignments
  ymwg <= 4_2.0;
  
  -- Multi-driven assignments
  desflsh <= '1';
  desflsh <= desflsh;
  desflsh <= '1';
  desflsh <= desflsh;
end isiau;

entity cc is
  port (zjsuv : in integer; zfquchuzzt : in bit);
end cc;

library ieee;
use ieee.std_logic_1164.all;

architecture sw of cc is
  signal ar : real;
  signal hegx : std_logic_vector(0 downto 1);
  signal jzdcy : real;
  signal bk : std_logic;
begin
  kwnyrie : entity work.ppbucbs
    port map (desflsh => bk, ymwg => jzdcy, dxz => hegx);
  vslw : entity work.ppbucbs
    port map (desflsh => bk, ymwg => ar, dxz => hegx);
  
  -- Multi-driven assignments
  hegx <= hegx;
end sw;



-- Seed after: 555746336031387429,4483133019030050441
