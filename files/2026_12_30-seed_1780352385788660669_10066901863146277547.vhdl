-- Seed: 1780352385788660669,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity xwd is
  port (bvctl : buffer std_logic; xiteoqzp : buffer std_logic; lraadc : linkage character; zqe : buffer boolean_vector(0 downto 2));
end xwd;

architecture au of xwd is
  
begin
  -- Single-driven assignments
  zqe <= (others => TRUE);
  
  -- Multi-driven assignments
  bvctl <= bvctl;
  bvctl <= 'W';
  xiteoqzp <= 'Z';
end au;

library ieee;
use ieee.std_logic_1164.all;

entity khtevl is
  port (ubyqxysjxq : out std_logic_vector(4 to 3); uxi : in severity_level; de : in integer; v : in std_logic_vector(4 to 1));
end khtevl;

library ieee;
use ieee.std_logic_1164.all;

architecture uofyib of khtevl is
  signal dyzsvwpp : boolean_vector(0 downto 2);
  signal kpgaktaqb : character;
  signal cgavq : std_logic;
  signal qcmzkhz : std_logic;
  signal u : boolean_vector(0 downto 2);
  signal jae : character;
  signal cxxqr : std_logic;
  signal lmu : boolean_vector(0 downto 2);
  signal ns : character;
  signal mcuszcd : std_logic;
  signal qezjh : boolean_vector(0 downto 2);
  signal tgg : character;
  signal z : std_logic;
  signal yqe : std_logic;
begin
  iqncygeig : entity work.xwd
    port map (bvctl => yqe, xiteoqzp => z, lraadc => tgg, zqe => qezjh);
  hyjdyaeu : entity work.xwd
    port map (bvctl => yqe, xiteoqzp => mcuszcd, lraadc => ns, zqe => lmu);
  kbtnmnq : entity work.xwd
    port map (bvctl => z, xiteoqzp => cxxqr, lraadc => jae, zqe => u);
  hpyysc : entity work.xwd
    port map (bvctl => qcmzkhz, xiteoqzp => cgavq, lraadc => kpgaktaqb, zqe => dyzsvwpp);
  
  -- Multi-driven assignments
  ubyqxysjxq <= v;
  yqe <= '1';
  cgavq <= '-';
end uofyib;



-- Seed after: 3422842317381132934,10066901863146277547
