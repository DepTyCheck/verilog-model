-- Seed: 3728429313092193233,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity vq is
  port (clvxliwt : buffer std_logic; qjidsu : inout real_vector(4 to 1); gal : out std_logic_vector(1 to 2); krsaccssgc : buffer std_logic);
end vq;

architecture fylos of vq is
  
begin
  -- Multi-driven assignments
  krsaccssgc <= krsaccssgc;
  krsaccssgc <= 'H';
end fylos;

library ieee;
use ieee.std_logic_1164.all;

entity urbgvea is
  port (jybhtv : out time; dnwhcj : linkage std_logic_vector(3 downto 3); ch : inout integer);
end urbgvea;

library ieee;
use ieee.std_logic_1164.all;

architecture bniconummk of urbgvea is
  signal tuyzgkhi : real_vector(4 to 1);
  signal ryjksrlty : std_logic_vector(1 to 2);
  signal r : real_vector(4 to 1);
  signal ucagirbyd : std_logic_vector(1 to 2);
  signal rpzcudqm : real_vector(4 to 1);
  signal ebb : std_logic;
  signal ykmdvqane : std_logic_vector(1 to 2);
  signal njvlfqeuxl : real_vector(4 to 1);
  signal edhzqfazdn : std_logic;
begin
  usbcqd : entity work.vq
    port map (clvxliwt => edhzqfazdn, qjidsu => njvlfqeuxl, gal => ykmdvqane, krsaccssgc => ebb);
  dpipqos : entity work.vq
    port map (clvxliwt => edhzqfazdn, qjidsu => rpzcudqm, gal => ucagirbyd, krsaccssgc => ebb);
  xymnkodhfn : entity work.vq
    port map (clvxliwt => edhzqfazdn, qjidsu => r, gal => ryjksrlty, krsaccssgc => edhzqfazdn);
  zxbx : entity work.vq
    port map (clvxliwt => edhzqfazdn, qjidsu => tuyzgkhi, gal => ryjksrlty, krsaccssgc => edhzqfazdn);
  
  -- Multi-driven assignments
  ucagirbyd <= ('0', '-');
  ebb <= edhzqfazdn;
end bniconummk;



-- Seed after: 16594164939477985379,4483133019030050441
