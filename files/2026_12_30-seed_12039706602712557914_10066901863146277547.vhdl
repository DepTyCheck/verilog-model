-- Seed: 12039706602712557914,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity bpnujgjyx is
  port (vx : buffer real; qrc : inout integer; jr : inout severity_level; xdvhcgc : in std_logic_vector(3 downto 3));
end bpnujgjyx;

architecture z of bpnujgjyx is
  
begin
  
end z;

library ieee;
use ieee.std_logic_1164.all;

entity kzdxglosjq is
  port (bbmec : linkage std_logic; kk : in real);
end kzdxglosjq;

architecture eshzi of kzdxglosjq is
  
begin
  
end eshzi;

library ieee;
use ieee.std_logic_1164.all;

entity cr is
  port (yqkb : buffer integer_vector(1 to 3); o : inout severity_level; wjw : buffer std_logic; qtyo : inout time);
end cr;

library ieee;
use ieee.std_logic_1164.all;

architecture h of cr is
  signal jzb : std_logic_vector(3 downto 3);
  signal zzxh : integer;
  signal z : real;
  signal hbxsa : std_logic_vector(3 downto 3);
  signal pyhg : severity_level;
  signal olir : integer;
  signal fxrixj : real;
  signal yxm : std_logic_vector(3 downto 3);
  signal faxiv : severity_level;
  signal zgnjlsv : integer;
  signal rwmg : real;
begin
  ydke : entity work.bpnujgjyx
    port map (vx => rwmg, qrc => zgnjlsv, jr => faxiv, xdvhcgc => yxm);
  mek : entity work.bpnujgjyx
    port map (vx => fxrixj, qrc => olir, jr => pyhg, xdvhcgc => hbxsa);
  whfa : entity work.bpnujgjyx
    port map (vx => z, qrc => zzxh, jr => o, xdvhcgc => jzb);
  
  -- Single-driven assignments
  qtyo <= 4.4 ps;
  yqkb <= yqkb;
  
  -- Multi-driven assignments
  jzb <= yxm;
  jzb <= "1";
  wjw <= wjw;
  hbxsa <= yxm;
end h;

library ieee;
use ieee.std_logic_1164.all;

entity eeoc is
  port (csprys : buffer time; ffmlfvwlc : buffer time; snnxuoejh : buffer std_logic_vector(4 downto 2); cgpvj : buffer severity_level);
end eeoc;

library ieee;
use ieee.std_logic_1164.all;

architecture i of eeoc is
  signal bsvbjh : integer;
  signal eaenpk : std_logic_vector(3 downto 3);
  signal fgxjxekj : severity_level;
  signal qhd : integer;
  signal fhpko : real;
  signal kuyxgk : real;
  signal oczx : std_logic;
begin
  zjxsjuqq : entity work.kzdxglosjq
    port map (bbmec => oczx, kk => kuyxgk);
  edjbbjlh : entity work.bpnujgjyx
    port map (vx => fhpko, qrc => qhd, jr => fgxjxekj, xdvhcgc => eaenpk);
  albdi : entity work.bpnujgjyx
    port map (vx => kuyxgk, qrc => bsvbjh, jr => cgpvj, xdvhcgc => eaenpk);
  
  -- Single-driven assignments
  ffmlfvwlc <= 1_0_1 ms;
  csprys <= 16#5_1# ns;
  
  -- Multi-driven assignments
  snnxuoejh <= ('H', '0', 'Z');
end i;



-- Seed after: 12666052675623552607,10066901863146277547
