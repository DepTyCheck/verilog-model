-- Seed: 2887272149882811527,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity xcrtoiv is
  port (voifxcl : buffer std_logic; jwvctii : out time; z : linkage severity_level; dq : buffer std_logic);
end xcrtoiv;

architecture rmfihsva of xcrtoiv is
  
begin
  -- Multi-driven assignments
  dq <= dq;
end rmfihsva;

entity fmzwra is
  port (pxumxjz : out time; miv : out real);
end fmzwra;

library ieee;
use ieee.std_logic_1164.all;

architecture efsxa of fmzwra is
  signal rze : std_logic;
  signal llxzbwk : severity_level;
  signal srxgtwobtz : std_logic;
  signal igfuyopsh : severity_level;
  signal yoiddeuyt : time;
  signal zttzm : severity_level;
  signal bnnu : time;
  signal abaxek : std_logic;
  signal uvzhew : severity_level;
  signal dqp : time;
  signal zntfyjzfb : std_logic;
begin
  pkydrhz : entity work.xcrtoiv
    port map (voifxcl => zntfyjzfb, jwvctii => dqp, z => uvzhew, dq => zntfyjzfb);
  m : entity work.xcrtoiv
    port map (voifxcl => abaxek, jwvctii => bnnu, z => zttzm, dq => zntfyjzfb);
  fty : entity work.xcrtoiv
    port map (voifxcl => abaxek, jwvctii => yoiddeuyt, z => igfuyopsh, dq => zntfyjzfb);
  vyji : entity work.xcrtoiv
    port map (voifxcl => srxgtwobtz, jwvctii => pxumxjz, z => llxzbwk, dq => rze);
  
  -- Single-driven assignments
  miv <= miv;
  
  -- Multi-driven assignments
  abaxek <= '0';
  zntfyjzfb <= '-';
  zntfyjzfb <= 'L';
  abaxek <= 'H';
end efsxa;

library ieee;
use ieee.std_logic_1164.all;

entity atji is
  port (ea : inout string(2 downto 4); fortnddkc : in time; pr : in std_logic_vector(4 downto 2));
end atji;

library ieee;
use ieee.std_logic_1164.all;

architecture yn of atji is
  signal bkjvqixjg : std_logic;
  signal y : severity_level;
  signal cth : time;
  signal qpt : std_logic;
  signal kcmbzesof : std_logic;
  signal ijurzbuad : severity_level;
  signal wtiyl : time;
  signal aazkey : real;
  signal onfcro : time;
  signal ifrpx : severity_level;
  signal bjt : time;
  signal bwf : std_logic;
begin
  c : entity work.xcrtoiv
    port map (voifxcl => bwf, jwvctii => bjt, z => ifrpx, dq => bwf);
  manes : entity work.fmzwra
    port map (pxumxjz => onfcro, miv => aazkey);
  ee : entity work.xcrtoiv
    port map (voifxcl => bwf, jwvctii => wtiyl, z => ijurzbuad, dq => kcmbzesof);
  hnnxvjc : entity work.xcrtoiv
    port map (voifxcl => qpt, jwvctii => cth, z => y, dq => bkjvqixjg);
  
  -- Single-driven assignments
  ea <= (others => ' ');
  
  -- Multi-driven assignments
  bwf <= qpt;
  bwf <= bwf;
  bwf <= kcmbzesof;
  qpt <= 'H';
end yn;



-- Seed after: 3443740118066838297,15087613411792430773
