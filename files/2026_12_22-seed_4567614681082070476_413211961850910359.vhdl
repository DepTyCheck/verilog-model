-- Seed: 4567614681082070476,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity w is
  port (uvr : buffer bit_vector(1 to 3); cazjeizlhj : out bit_vector(4 to 0); inwpgvy : inout bit; zjx : in std_logic);
end w;

architecture infc of w is
  
begin
  
end infc;

library ieee;
use ieee.std_logic_1164.all;

entity fmexe is
  port (php : buffer time; rmutnbkty : buffer std_logic_vector(3 downto 3); uc : linkage std_logic; xpioi : linkage time);
end fmexe;

library ieee;
use ieee.std_logic_1164.all;

architecture nuccx of fmexe is
  signal vqe : std_logic;
  signal p : bit;
  signal stmd : bit_vector(4 to 0);
  signal chy : bit_vector(1 to 3);
  signal elultsdpd : std_logic;
  signal bnqhflnf : bit;
  signal zy : bit_vector(4 to 0);
  signal hhgacdktsl : bit_vector(1 to 3);
begin
  zrs : entity work.w
    port map (uvr => hhgacdktsl, cazjeizlhj => zy, inwpgvy => bnqhflnf, zjx => elultsdpd);
  tj : entity work.w
    port map (uvr => chy, cazjeizlhj => stmd, inwpgvy => p, zjx => vqe);
  
  -- Single-driven assignments
  php <= php;
  
  -- Multi-driven assignments
  rmutnbkty <= rmutnbkty;
  rmutnbkty <= rmutnbkty;
  rmutnbkty <= rmutnbkty;
end nuccx;

library ieee;
use ieee.std_logic_1164.all;

entity xziopqjre is
  port (sdp : out bit; qm : in std_logic_vector(1 downto 4));
end xziopqjre;

library ieee;
use ieee.std_logic_1164.all;

architecture fniemtg of xziopqjre is
  signal hcmclgqs : bit;
  signal kdfn : bit_vector(4 to 0);
  signal likmqfs : bit_vector(1 to 3);
  signal iuncnisg : time;
  signal thstwdai : std_logic;
  signal laowjnri : std_logic_vector(3 downto 3);
  signal ffeoqgu : time;
begin
  zqo : entity work.fmexe
    port map (php => ffeoqgu, rmutnbkty => laowjnri, uc => thstwdai, xpioi => iuncnisg);
  utmpw : entity work.w
    port map (uvr => likmqfs, cazjeizlhj => kdfn, inwpgvy => hcmclgqs, zjx => thstwdai);
end fniemtg;



-- Seed after: 1977258199018214795,413211961850910359
