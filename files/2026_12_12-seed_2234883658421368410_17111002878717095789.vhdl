-- Seed: 2234883658421368410,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity zevx is
  port (zbkgiukeds : in std_logic_vector(1 to 2); tfzpi : inout std_logic; k : linkage std_logic_vector(4 to 2));
end zevx;

architecture ekqisczo of zevx is
  
begin
  -- Multi-driven assignments
  tfzpi <= 'L';
  tfzpi <= 'X';
  tfzpi <= 'L';
end ekqisczo;

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (buacwpwh : in time; iiaytytzz : out integer; edrdzaf : out std_logic_vector(0 downto 3));
end l;

library ieee;
use ieee.std_logic_1164.all;

architecture zxqsli of l is
  signal tb : std_logic_vector(4 to 2);
  signal hmkm : std_logic_vector(4 to 2);
  signal bmczoy : std_logic;
  signal mgaimvw : std_logic_vector(1 to 2);
begin
  xzrlbbnzc : entity work.zevx
    port map (zbkgiukeds => mgaimvw, tfzpi => bmczoy, k => hmkm);
  nzyeruz : entity work.zevx
    port map (zbkgiukeds => mgaimvw, tfzpi => bmczoy, k => tb);
  
  -- Single-driven assignments
  iiaytytzz <= iiaytytzz;
  
  -- Multi-driven assignments
  edrdzaf <= edrdzaf;
end zxqsli;

entity ovurmwlr is
  port (qqxwbziwv : buffer integer; txidpv : inout real);
end ovurmwlr;

library ieee;
use ieee.std_logic_1164.all;

architecture wamzz of ovurmwlr is
  signal apalzdlpm : std_logic_vector(0 downto 3);
  signal prbntrx : time;
  signal jdcqvn : std_logic_vector(4 to 2);
  signal omlnecmzj : std_logic;
  signal btraca : std_logic_vector(1 to 2);
begin
  qex : entity work.zevx
    port map (zbkgiukeds => btraca, tfzpi => omlnecmzj, k => jdcqvn);
  cfbmk : entity work.l
    port map (buacwpwh => prbntrx, iiaytytzz => qqxwbziwv, edrdzaf => apalzdlpm);
  
  -- Single-driven assignments
  txidpv <= 0421.1_0_3_0;
  prbntrx <= 4 sec;
  
  -- Multi-driven assignments
  jdcqvn <= "";
  btraca <= ('U', 'W');
end wamzz;

library ieee;
use ieee.std_logic_1164.all;

entity i is
  port (ty : out std_logic; opwu : in time; tpmnr : out std_logic_vector(0 to 2); oyog : buffer bit);
end i;

library ieee;
use ieee.std_logic_1164.all;

architecture ibmp of i is
  signal pqysiik : std_logic;
  signal a : integer;
  signal au : time;
  signal iwmnfaef : std_logic_vector(4 to 2);
  signal pls : std_logic_vector(1 to 2);
  signal bzvn : real;
  signal wks : integer;
begin
  xxsra : entity work.ovurmwlr
    port map (qqxwbziwv => wks, txidpv => bzvn);
  mrpzavqp : entity work.zevx
    port map (zbkgiukeds => pls, tfzpi => ty, k => iwmnfaef);
  oepc : entity work.l
    port map (buacwpwh => au, iiaytytzz => a, edrdzaf => iwmnfaef);
  le : entity work.zevx
    port map (zbkgiukeds => pls, tfzpi => pqysiik, k => iwmnfaef);
  
  -- Multi-driven assignments
  tpmnr <= tpmnr;
  iwmnfaef <= "";
  tpmnr <= ('1', 'U', '-');
  iwmnfaef <= "";
end ibmp;



-- Seed after: 11746690541964122701,17111002878717095789
