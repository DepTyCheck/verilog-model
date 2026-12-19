-- Seed: 11547100981210427781,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity duvs is
  port (sogg : inout std_logic; mvjzjd : out std_logic_vector(4 downto 2));
end duvs;

architecture fmf of duvs is
  
begin
  -- Multi-driven assignments
  sogg <= 'H';
  mvjzjd <= mvjzjd;
  sogg <= sogg;
end fmf;

library ieee;
use ieee.std_logic_1164.all;

entity uuwc is
  port (eubvw : linkage boolean; igggu : buffer std_logic_vector(1 to 3));
end uuwc;

library ieee;
use ieee.std_logic_1164.all;

architecture iw of uuwc is
  signal f : std_logic;
begin
  eufonlx : entity work.duvs
    port map (sogg => f, mvjzjd => igggu);
  
  -- Multi-driven assignments
  igggu <= ('1', '1', 'U');
end iw;

library ieee;
use ieee.std_logic_1164.all;

entity rjttnjm is
  port (cksgujirke : inout integer; dcbpsgbnwe : in std_logic; yjprhzupep : inout real);
end rjttnjm;

library ieee;
use ieee.std_logic_1164.all;

architecture zg of rjttnjm is
  signal uvjt : boolean;
  signal l : std_logic_vector(4 downto 2);
  signal zexkuxwgv : std_logic;
  signal h : boolean;
  signal xmkqlkr : std_logic_vector(1 to 3);
  signal skqf : boolean;
begin
  dzsbrypj : entity work.uuwc
    port map (eubvw => skqf, igggu => xmkqlkr);
  myjg : entity work.uuwc
    port map (eubvw => h, igggu => xmkqlkr);
  zyfwmdpgop : entity work.duvs
    port map (sogg => zexkuxwgv, mvjzjd => l);
  ppesvcsdn : entity work.uuwc
    port map (eubvw => uvjt, igggu => xmkqlkr);
  
  -- Single-driven assignments
  yjprhzupep <= 8#75146.75400#;
  cksgujirke <= cksgujirke;
end zg;

library ieee;
use ieee.std_logic_1164.all;

entity ndmpufzz is
  port (ag : in std_logic_vector(1 downto 3); fqunzyy : buffer real; tz : buffer std_logic);
end ndmpufzz;

library ieee;
use ieee.std_logic_1164.all;

architecture ziih of ndmpufzz is
  signal di : std_logic_vector(4 downto 2);
  signal cpw : std_logic;
begin
  kmsket : entity work.duvs
    port map (sogg => cpw, mvjzjd => di);
  
  -- Single-driven assignments
  fqunzyy <= fqunzyy;
  
  -- Multi-driven assignments
  di <= di;
end ziih;



-- Seed after: 12682643142043737027,1238525327552258959
