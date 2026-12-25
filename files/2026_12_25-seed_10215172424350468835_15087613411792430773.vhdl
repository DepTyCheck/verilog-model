-- Seed: 10215172424350468835,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity ndfipoqdw is
  port (ub : in boolean; rujdvgziw : linkage std_logic_vector(2 downto 2); osgjyzhcei : inout real_vector(0 to 2));
end ndfipoqdw;

architecture bivtfkhkrd of ndfipoqdw is
  
begin
  -- Single-driven assignments
  osgjyzhcei <= (3_4_2_2_1.32, 1_1_2.3_1_3_1, 8#6.2_3#);
end bivtfkhkrd;

entity xlo is
  port (spgawqm : out real);
end xlo;

library ieee;
use ieee.std_logic_1164.all;

architecture ab of xlo is
  signal cvspqp : real_vector(0 to 2);
  signal dxggnasn : boolean;
  signal fkmjheiutr : real_vector(0 to 2);
  signal yxaz : std_logic_vector(2 downto 2);
  signal akins : boolean;
begin
  zxox : entity work.ndfipoqdw
    port map (ub => akins, rujdvgziw => yxaz, osgjyzhcei => fkmjheiutr);
  n : entity work.ndfipoqdw
    port map (ub => dxggnasn, rujdvgziw => yxaz, osgjyzhcei => cvspqp);
  
  -- Single-driven assignments
  dxggnasn <= FALSE;
  spgawqm <= 0_3_1_0.02;
  akins <= FALSE;
  
  -- Multi-driven assignments
  yxaz <= (others => 'W');
  yxaz <= yxaz;
end ab;

library ieee;
use ieee.std_logic_1164.all;

entity tyxsfprsjr is
  port (pzp : out std_logic_vector(4 downto 1); wr : in bit_vector(3 downto 2); vgp : in bit);
end tyxsfprsjr;

library ieee;
use ieee.std_logic_1164.all;

architecture nsitcmxrz of tyxsfprsjr is
  signal sxyimt : real;
  signal hkdwq : real;
  signal qwsefz : real;
  signal n : real_vector(0 to 2);
  signal mxbjnna : std_logic_vector(2 downto 2);
  signal fvkcraqm : boolean;
begin
  vh : entity work.ndfipoqdw
    port map (ub => fvkcraqm, rujdvgziw => mxbjnna, osgjyzhcei => n);
  s : entity work.xlo
    port map (spgawqm => qwsefz);
  e : entity work.xlo
    port map (spgawqm => hkdwq);
  eobzt : entity work.xlo
    port map (spgawqm => sxyimt);
  
  -- Single-driven assignments
  fvkcraqm <= FALSE;
  
  -- Multi-driven assignments
  pzp <= ('0', 'W', 'U', 'L');
  pzp <= pzp;
  mxbjnna <= "H";
  mxbjnna <= mxbjnna;
end nsitcmxrz;



-- Seed after: 12136683151461489437,15087613411792430773
