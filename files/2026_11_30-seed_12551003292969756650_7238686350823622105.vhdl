-- Seed: 12551003292969756650,7238686350823622105

entity eaanmfjfhg is
  port (xsnxo : inout real; g : out integer_vector(3 downto 4));
end eaanmfjfhg;

architecture dhw of eaanmfjfhg is
  
begin
  -- Single-driven assignments
  g <= (others => 0);
  xsnxo <= 3_0_0_0_2.4;
end dhw;

library ieee;
use ieee.std_logic_1164.all;

entity usgwdj is
  port (xqixccy : out std_logic_vector(2 to 1); r : linkage time);
end usgwdj;

architecture qwqgdicmt of usgwdj is
  signal gxodwms : integer_vector(3 downto 4);
  signal fbdsusm : real;
begin
  ifx : entity work.eaanmfjfhg
    port map (xsnxo => fbdsusm, g => gxodwms);
  
  -- Multi-driven assignments
  xqixccy <= xqixccy;
  xqixccy <= xqixccy;
end qwqgdicmt;

entity swotciub is
  port (qqloije : out real);
end swotciub;

library ieee;
use ieee.std_logic_1164.all;

architecture kmhvdqyx of swotciub is
  signal spi : time;
  signal jlvbefcq : std_logic_vector(2 to 1);
  signal yiljol : integer_vector(3 downto 4);
begin
  g : entity work.eaanmfjfhg
    port map (xsnxo => qqloije, g => yiljol);
  otzqg : entity work.usgwdj
    port map (xqixccy => jlvbefcq, r => spi);
  
  -- Multi-driven assignments
  jlvbefcq <= (others => '0');
end kmhvdqyx;

entity xhtax is
  port (bsblte : in time);
end xhtax;

library ieee;
use ieee.std_logic_1164.all;

architecture a of xhtax is
  signal fjmhytzcm : integer_vector(3 downto 4);
  signal oth : real;
  signal tzryevejcu : time;
  signal bghn : std_logic_vector(2 to 1);
begin
  pcut : entity work.usgwdj
    port map (xqixccy => bghn, r => tzryevejcu);
  thbs : entity work.eaanmfjfhg
    port map (xsnxo => oth, g => fjmhytzcm);
  
  -- Multi-driven assignments
  bghn <= bghn;
  bghn <= bghn;
end a;



-- Seed after: 5827507907189460873,7238686350823622105
