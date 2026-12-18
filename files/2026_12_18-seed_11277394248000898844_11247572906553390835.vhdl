-- Seed: 11277394248000898844,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (q : out time; mrmqjgz : out real_vector(2 downto 2); lyy : out std_logic_vector(3 to 2); hrkzp : out bit);
end a;

architecture bqqc of a is
  
begin
  
end bqqc;

library ieee;
use ieee.std_logic_1164.all;

entity ykqniiopyf is
  port (xdq : buffer time; znvk : inout time; bsgczg : linkage real; kmumu : inout std_logic);
end ykqniiopyf;

library ieee;
use ieee.std_logic_1164.all;

architecture tmkjd of ykqniiopyf is
  signal tjo : bit;
  signal yl : std_logic_vector(3 to 2);
  signal mcvnkj : real_vector(2 downto 2);
  signal xvekjtagr : time;
  signal nfvplcemk : bit;
  signal bk : std_logic_vector(3 to 2);
  signal ypulxhagks : real_vector(2 downto 2);
  signal efudvvcm : time;
  signal chrq : bit;
  signal itjds : real_vector(2 downto 2);
  signal rbsreohray : bit;
  signal spmsm : std_logic_vector(3 to 2);
  signal p : real_vector(2 downto 2);
  signal rk : time;
begin
  nirdpnzm : entity work.a
    port map (q => rk, mrmqjgz => p, lyy => spmsm, hrkzp => rbsreohray);
  dnwhohp : entity work.a
    port map (q => znvk, mrmqjgz => itjds, lyy => spmsm, hrkzp => chrq);
  rolwa : entity work.a
    port map (q => efudvvcm, mrmqjgz => ypulxhagks, lyy => bk, hrkzp => nfvplcemk);
  rfxzy : entity work.a
    port map (q => xvekjtagr, mrmqjgz => mcvnkj, lyy => yl, hrkzp => tjo);
  
  -- Single-driven assignments
  xdq <= efudvvcm;
end tmkjd;



-- Seed after: 8945914937180942180,11247572906553390835
