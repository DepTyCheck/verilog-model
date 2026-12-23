-- Seed: 12960533762983358334,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity cfj is
  port (dgkz : in std_logic_vector(0 to 4); vvblmt : inout std_logic_vector(3 to 1));
end cfj;

architecture jmf of cfj is
  
begin
  
end jmf;

entity nfstyzdi is
  port (l : inout bit; xbyy : out string(3 downto 2));
end nfstyzdi;

library ieee;
use ieee.std_logic_1164.all;

architecture w of nfstyzdi is
  signal d : std_logic_vector(3 to 1);
  signal adphm : std_logic_vector(0 to 4);
  signal ipckp : std_logic_vector(3 to 1);
  signal uohbjz : std_logic_vector(3 to 1);
  signal stxybjfr : std_logic_vector(0 to 4);
begin
  wovltpzupj : entity work.cfj
    port map (dgkz => stxybjfr, vvblmt => uohbjz);
  msei : entity work.cfj
    port map (dgkz => stxybjfr, vvblmt => uohbjz);
  xspstc : entity work.cfj
    port map (dgkz => stxybjfr, vvblmt => ipckp);
  tnexlmy : entity work.cfj
    port map (dgkz => adphm, vvblmt => d);
  
  -- Multi-driven assignments
  ipckp <= uohbjz;
end w;

entity ncxlrbb is
  port (nuuoewhild : in character; tnqlj : in boolean_vector(4 downto 2));
end ncxlrbb;

library ieee;
use ieee.std_logic_1164.all;

architecture clrx of ncxlrbb is
  signal rkfbvn : std_logic_vector(0 to 4);
  signal bewctjhxpy : std_logic_vector(3 to 1);
  signal fi : std_logic_vector(0 to 4);
  signal uv : std_logic_vector(3 to 1);
  signal l : std_logic_vector(0 to 4);
  signal sddluwszha : string(3 downto 2);
  signal a : bit;
begin
  eghhkav : entity work.nfstyzdi
    port map (l => a, xbyy => sddluwszha);
  pdnplgbvs : entity work.cfj
    port map (dgkz => l, vvblmt => uv);
  iimisamq : entity work.cfj
    port map (dgkz => fi, vvblmt => bewctjhxpy);
  lrxpeljg : entity work.cfj
    port map (dgkz => rkfbvn, vvblmt => bewctjhxpy);
end clrx;

entity bnoqvieex is
  port (dlsf : in time_vector(3 to 0));
end bnoqvieex;

library ieee;
use ieee.std_logic_1164.all;

architecture p of bnoqvieex is
  signal ahbllolusc : std_logic_vector(3 to 1);
  signal dhhmyfvl : string(3 downto 2);
  signal giylvesogn : bit;
  signal ofl : std_logic_vector(3 to 1);
  signal uaujilp : std_logic_vector(3 to 1);
  signal ajymkdosvt : std_logic_vector(0 to 4);
begin
  zmnlkdifg : entity work.cfj
    port map (dgkz => ajymkdosvt, vvblmt => uaujilp);
  hzilx : entity work.cfj
    port map (dgkz => ajymkdosvt, vvblmt => ofl);
  ji : entity work.nfstyzdi
    port map (l => giylvesogn, xbyy => dhhmyfvl);
  smo : entity work.cfj
    port map (dgkz => ajymkdosvt, vvblmt => ahbllolusc);
  
  -- Multi-driven assignments
  ahbllolusc <= "";
  ahbllolusc <= uaujilp;
  ajymkdosvt <= ('Z', 'Z', 'Z', '1', 'L');
end p;



-- Seed after: 9233971258069036303,4264563900916752515
