-- Seed: 5824029757789305817,4264563900916752515

entity ui is
  port (vnrnvgw : in time);
end ui;

architecture nuunurve of ui is
  
begin
  
end nuunurve;

library ieee;
use ieee.std_logic_1164.all;

entity pgvxqorpo is
  port (wlld : buffer boolean; z : buffer integer; vgcnsl : linkage std_logic_vector(4 downto 1); az : out real);
end pgvxqorpo;

architecture wpfdrgnm of pgvxqorpo is
  signal fma : time;
  signal nlzkmduvso : time;
begin
  zeqplvv : entity work.ui
    port map (vnrnvgw => nlzkmduvso);
  nmhpmuwf : entity work.ui
    port map (vnrnvgw => nlzkmduvso);
  ypcmwiiuxb : entity work.ui
    port map (vnrnvgw => fma);
  mxtaif : entity work.ui
    port map (vnrnvgw => fma);
  
  -- Single-driven assignments
  az <= az;
  nlzkmduvso <= 1 hr;
  z <= z;
  fma <= 8#41.5_2_5_1_5# ns;
  wlld <= TRUE;
end wpfdrgnm;

entity wcfmgr is
  port (v : out time_vector(3 downto 4); k : in time; cxngeyma : inout bit);
end wcfmgr;

library ieee;
use ieee.std_logic_1164.all;

architecture xoguth of wcfmgr is
  signal pzznvcmv : real;
  signal xq : std_logic_vector(4 downto 1);
  signal b : integer;
  signal riszuv : boolean;
begin
  cl : entity work.pgvxqorpo
    port map (wlld => riszuv, z => b, vgcnsl => xq, az => pzznvcmv);
  
  -- Single-driven assignments
  cxngeyma <= '0';
  
  -- Multi-driven assignments
  xq <= xq;
end xoguth;

entity jlf is
  port (inq : out integer; bllbf : out boolean);
end jlf;

library ieee;
use ieee.std_logic_1164.all;

architecture weobpbbz of jlf is
  signal v : time;
  signal uhh : bit;
  signal nwxadpkf : time_vector(3 downto 4);
  signal xim : time;
  signal dymhkwdpam : real;
  signal wvuf : std_logic_vector(4 downto 1);
  signal gpxaljc : integer;
  signal zqrlmau : boolean;
begin
  ziohndgz : entity work.pgvxqorpo
    port map (wlld => zqrlmau, z => gpxaljc, vgcnsl => wvuf, az => dymhkwdpam);
  yfyakma : entity work.ui
    port map (vnrnvgw => xim);
  zblkyp : entity work.wcfmgr
    port map (v => nwxadpkf, k => xim, cxngeyma => uhh);
  ersoshkrt : entity work.ui
    port map (vnrnvgw => v);
  
  -- Multi-driven assignments
  wvuf <= ('Z', 'X', 'Z', '1');
end weobpbbz;



-- Seed after: 2003916757059614429,4264563900916752515
