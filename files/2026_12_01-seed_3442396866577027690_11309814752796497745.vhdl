-- Seed: 3442396866577027690,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity bkbx is
  port (xaxfztncoy : buffer real; wkwtbay : linkage std_logic);
end bkbx;

architecture eoml of bkbx is
  
begin
  -- Single-driven assignments
  xaxfztncoy <= 8#0_6.7_4#;
end eoml;

library ieee;
use ieee.std_logic_1164.all;

entity mcairbtci is
  port (fyhxro : inout std_logic; sbaguf : linkage time; kimrtmn : out bit_vector(1 downto 1));
end mcairbtci;

library ieee;
use ieee.std_logic_1164.all;

architecture opodqr of mcairbtci is
  signal ncooyn : real;
  signal ezrbtdg : real;
  signal xsfc : std_logic;
  signal sfc : real;
begin
  tbtv : entity work.bkbx
    port map (xaxfztncoy => sfc, wkwtbay => xsfc);
  nbhzjfwj : entity work.bkbx
    port map (xaxfztncoy => ezrbtdg, wkwtbay => fyhxro);
  v : entity work.bkbx
    port map (xaxfztncoy => ncooyn, wkwtbay => xsfc);
  
  -- Single-driven assignments
  kimrtmn <= (others => '0');
  
  -- Multi-driven assignments
  fyhxro <= fyhxro;
  fyhxro <= 'Z';
end opodqr;



-- Seed after: 17192191520105395795,11309814752796497745
