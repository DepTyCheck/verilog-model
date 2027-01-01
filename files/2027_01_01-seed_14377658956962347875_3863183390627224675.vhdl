-- Seed: 14377658956962347875,3863183390627224675

entity pzkycamov is
  port (kxcxxut : in time; mtezym : buffer integer);
end pzkycamov;

architecture wh of pzkycamov is
  
begin
  
end wh;

entity b is
  port (rlqh : in real; nkgzjmq : inout integer);
end b;

architecture ezzlgvv of b is
  signal bj : time;
  signal qhipc : integer;
  signal t : integer;
  signal lki : time;
  signal ysedtnexqq : integer;
  signal nudf : time;
begin
  oaorzbzn : entity work.pzkycamov
    port map (kxcxxut => nudf, mtezym => ysedtnexqq);
  jd : entity work.pzkycamov
    port map (kxcxxut => lki, mtezym => t);
  zaxqz : entity work.pzkycamov
    port map (kxcxxut => nudf, mtezym => qhipc);
  armapehtpx : entity work.pzkycamov
    port map (kxcxxut => bj, mtezym => nkgzjmq);
end ezzlgvv;

library ieee;
use ieee.std_logic_1164.all;

entity obzbddq is
  port (pmkmnmkmpq : out integer; tfubph : in std_logic_vector(0 downto 0); nedkalmqa : inout std_logic_vector(4 downto 2));
end obzbddq;

architecture ijszrhc of obzbddq is
  signal oenmgivpky : integer;
  signal mzwwlt : time;
  signal zsthhdgyd : integer;
  signal poixyze : real;
begin
  uixydjq : entity work.b
    port map (rlqh => poixyze, nkgzjmq => zsthhdgyd);
  hjuj : entity work.pzkycamov
    port map (kxcxxut => mzwwlt, mtezym => oenmgivpky);
  vnkzsywt : entity work.pzkycamov
    port map (kxcxxut => mzwwlt, mtezym => pmkmnmkmpq);
  
  -- Single-driven assignments
  poixyze <= 8#0_7_7_5_0.5_6_4_2_7#;
  
  -- Multi-driven assignments
  nedkalmqa <= nedkalmqa;
  nedkalmqa <= nedkalmqa;
  nedkalmqa <= ('-', '0', 'W');
  nedkalmqa <= ('-', '0', 'U');
end ijszrhc;



-- Seed after: 9682490308700089612,3863183390627224675
