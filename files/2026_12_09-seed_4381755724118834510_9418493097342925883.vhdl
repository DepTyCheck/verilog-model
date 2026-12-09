-- Seed: 4381755724118834510,9418493097342925883

entity a is
  port (onwvpk : out boolean_vector(0 downto 3); ebogyryuc : out integer; blbt : out real; lwbogib : out time);
end a;

architecture zhbtvdetkn of a is
  
begin
  -- Single-driven assignments
  ebogyryuc <= 8#17#;
  onwvpk <= onwvpk;
  lwbogib <= lwbogib;
end zhbtvdetkn;

entity s is
  port (xcajkni : buffer integer; bczmromx : inout time);
end s;

architecture yptpsjj of s is
  signal hzuxdaq : real;
  signal beza : boolean_vector(0 downto 3);
  signal ctxogd : time;
  signal ae : real;
  signal d : integer;
  signal pworuuwgjx : boolean_vector(0 downto 3);
  signal n : time;
  signal xicd : real;
  signal coxyms : integer;
  signal lltbtnnrg : boolean_vector(0 downto 3);
begin
  hzrrz : entity work.a
    port map (onwvpk => lltbtnnrg, ebogyryuc => coxyms, blbt => xicd, lwbogib => n);
  vblrhsu : entity work.a
    port map (onwvpk => pworuuwgjx, ebogyryuc => d, blbt => ae, lwbogib => ctxogd);
  ip : entity work.a
    port map (onwvpk => beza, ebogyryuc => xcajkni, blbt => hzuxdaq, lwbogib => bczmromx);
end yptpsjj;

library ieee;
use ieee.std_logic_1164.all;

entity hkblnrhlq is
  port (brotxifgys : linkage integer; zzkg : inout std_logic);
end hkblnrhlq;

architecture vcjwlvwyb of hkblnrhlq is
  signal nteg : time;
  signal cxhqcwtqz : real;
  signal w : integer;
  signal momfhthwy : boolean_vector(0 downto 3);
  signal luggevqx : time;
  signal yfcuqjff : integer;
  signal okjfu : time;
  signal iewmxmfwz : real;
  signal ulnsqlxhn : integer;
  signal dyrgihp : boolean_vector(0 downto 3);
begin
  knljkiu : entity work.a
    port map (onwvpk => dyrgihp, ebogyryuc => ulnsqlxhn, blbt => iewmxmfwz, lwbogib => okjfu);
  fri : entity work.s
    port map (xcajkni => yfcuqjff, bczmromx => luggevqx);
  ygwuf : entity work.a
    port map (onwvpk => momfhthwy, ebogyryuc => w, blbt => cxhqcwtqz, lwbogib => nteg);
  
  -- Multi-driven assignments
  zzkg <= zzkg;
  zzkg <= 'Z';
end vcjwlvwyb;



-- Seed after: 12723267233500941735,9418493097342925883
