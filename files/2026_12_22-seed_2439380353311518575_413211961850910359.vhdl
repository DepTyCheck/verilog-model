-- Seed: 2439380353311518575,413211961850910359

entity ivpdarmkg is
  port (kgezme : linkage real; igg : out boolean; ulellv : inout boolean_vector(2 downto 1); dzoybgxr : inout bit_vector(2 downto 1));
end ivpdarmkg;

architecture gwo of ivpdarmkg is
  
begin
  -- Single-driven assignments
  dzoybgxr <= ('1', '1');
  ulellv <= (TRUE, TRUE);
  igg <= TRUE;
end gwo;

library ieee;
use ieee.std_logic_1164.all;

entity vqyrpruho is
  port (qsmpof : out std_logic_vector(2 to 1));
end vqyrpruho;

architecture pu of vqyrpruho is
  signal p : bit_vector(2 downto 1);
  signal ysasl : boolean_vector(2 downto 1);
  signal ecgqo : boolean;
  signal rvtls : real;
begin
  trkdkq : entity work.ivpdarmkg
    port map (kgezme => rvtls, igg => ecgqo, ulellv => ysasl, dzoybgxr => p);
  
  -- Multi-driven assignments
  qsmpof <= (others => '0');
  qsmpof <= (others => '0');
end pu;

entity t is
  port (nxcjnzii : buffer real_vector(3 to 2); mty : inout integer; zjdn : linkage bit; ycwpc : in integer);
end t;

architecture isrhxebviy of t is
  
begin
  -- Single-driven assignments
  nxcjnzii <= (others => 0.0);
  mty <= ycwpc;
end isrhxebviy;

library ieee;
use ieee.std_logic_1164.all;

entity nclarrlzc is
  port (fdc : buffer time; khszn : inout std_logic_vector(0 to 4); lfl : out real);
end nclarrlzc;

library ieee;
use ieee.std_logic_1164.all;

architecture lzavwndjyb of nclarrlzc is
  signal naks : std_logic_vector(2 to 1);
begin
  vrecucd : entity work.vqyrpruho
    port map (qsmpof => naks);
  
  -- Single-driven assignments
  lfl <= lfl;
  fdc <= 4 us;
  
  -- Multi-driven assignments
  khszn <= khszn;
  khszn <= ('-', '1', 'U', '0', 'Z');
  naks <= "";
  khszn <= "11HLH";
end lzavwndjyb;



-- Seed after: 2497083144172117592,413211961850910359
