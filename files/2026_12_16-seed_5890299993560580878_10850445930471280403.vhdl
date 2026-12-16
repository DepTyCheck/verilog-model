-- Seed: 5890299993560580878,10850445930471280403

entity pdhyb is
  port (mhftzp : buffer real_vector(1 downto 3));
end pdhyb;

architecture dxcdnn of pdhyb is
  
begin
  -- Single-driven assignments
  mhftzp <= (others => 0.0);
end dxcdnn;

entity aqbgmaij is
  port (owf : out real);
end aqbgmaij;

architecture x of aqbgmaij is
  signal yth : real_vector(1 downto 3);
  signal lqtfimtbl : real_vector(1 downto 3);
  signal utcxtxmz : real_vector(1 downto 3);
  signal sfhxhagyo : real_vector(1 downto 3);
begin
  gqu : entity work.pdhyb
    port map (mhftzp => sfhxhagyo);
  ohistlewo : entity work.pdhyb
    port map (mhftzp => utcxtxmz);
  muhmrxumoi : entity work.pdhyb
    port map (mhftzp => lqtfimtbl);
  dstar : entity work.pdhyb
    port map (mhftzp => yth);
end x;

entity pdvywo is
  port (yiwi : buffer time);
end pdvywo;

architecture khd of pdvywo is
  signal hiners : real_vector(1 downto 3);
  signal ukzbiktfuc : real_vector(1 downto 3);
  signal yfxrdq : real_vector(1 downto 3);
begin
  fc : entity work.pdhyb
    port map (mhftzp => yfxrdq);
  xrg : entity work.pdhyb
    port map (mhftzp => ukzbiktfuc);
  h : entity work.pdhyb
    port map (mhftzp => hiners);
  
  -- Single-driven assignments
  yiwi <= 1 hr;
end khd;

library ieee;
use ieee.std_logic_1164.all;

entity bmc is
  port (olrstrjg : buffer integer; xrcn : out std_logic; odbyk : in std_logic);
end bmc;

architecture hcakaocyjg of bmc is
  
begin
  -- Single-driven assignments
  olrstrjg <= 4_4_1_3;
end hcakaocyjg;



-- Seed after: 6811058427504832678,10850445930471280403
