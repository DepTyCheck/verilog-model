-- Seed: 15012213088108998312,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity nemkncn is
  port (j : in std_logic_vector(4 downto 4); venyyf : out std_logic_vector(3 downto 2));
end nemkncn;

architecture w of nemkncn is
  
begin
  -- Multi-driven assignments
  venyyf <= venyyf;
end w;

entity ldyid is
  port (hbp : linkage integer);
end ldyid;

library ieee;
use ieee.std_logic_1164.all;

architecture dptl of ldyid is
  signal oibvdm : std_logic_vector(3 downto 2);
  signal tacayh : std_logic_vector(4 downto 4);
begin
  oxhzsrrp : entity work.nemkncn
    port map (j => tacayh, venyyf => oibvdm);
end dptl;

library ieee;
use ieee.std_logic_1164.all;

entity opybllhbl is
  port (kiowempkq : inout std_logic; h : linkage severity_level; uavooszsum : in std_logic; oocwthss : linkage std_logic);
end opybllhbl;

library ieee;
use ieee.std_logic_1164.all;

architecture zkgpb of opybllhbl is
  signal pvjf : std_logic_vector(3 downto 2);
  signal buxobjmt : std_logic_vector(4 downto 4);
  signal o : integer;
  signal qr : std_logic_vector(3 downto 2);
  signal neqjllatkn : std_logic_vector(4 downto 4);
begin
  gzj : entity work.nemkncn
    port map (j => neqjllatkn, venyyf => qr);
  fxn : entity work.ldyid
    port map (hbp => o);
  sdhgq : entity work.nemkncn
    port map (j => buxobjmt, venyyf => pvjf);
  cxwkiuovg : entity work.nemkncn
    port map (j => neqjllatkn, venyyf => qr);
  
  -- Multi-driven assignments
  kiowempkq <= '1';
end zkgpb;

entity kmglwm is
  port (boqrxj : linkage real_vector(0 to 1); crcofp : linkage real; yaljc : out time);
end kmglwm;

library ieee;
use ieee.std_logic_1164.all;

architecture ltgfj of kmglwm is
  signal uhom : std_logic_vector(3 downto 2);
  signal mwflmiuj : std_logic_vector(4 downto 4);
  signal aa : std_logic_vector(3 downto 2);
  signal de : std_logic_vector(4 downto 4);
  signal ba : integer;
begin
  jvxyozoyf : entity work.ldyid
    port map (hbp => ba);
  hdzocf : entity work.nemkncn
    port map (j => de, venyyf => aa);
  amfwqrw : entity work.nemkncn
    port map (j => mwflmiuj, venyyf => uhom);
  
  -- Single-driven assignments
  yaljc <= 16#A_6# us;
  
  -- Multi-driven assignments
  de <= de;
  uhom <= aa;
  aa <= aa;
end ltgfj;



-- Seed after: 9904929306115396611,4264563900916752515
