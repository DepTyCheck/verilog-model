-- Seed: 7317005378104097240,16975599239068076935

entity ul is
  port (ipscszihbv : inout time; ixhxcjvrjk : buffer character; maj : out time; iijmxzlke : in bit);
end ul;

architecture jwnjheegwn of ul is
  
begin
  -- Single-driven assignments
  maj <= 3.1_0 fs;
end jwnjheegwn;

entity howcb is
  port (vpiothb : in time);
end howcb;

architecture rburyyy of howcb is
  signal bfsmfni : bit;
  signal eserinq : time;
  signal ezj : character;
  signal hb : time;
  signal yleuthtopk : bit;
  signal e : time;
  signal tfqplqsor : character;
  signal ubxikkcsw : time;
begin
  ylhgntmr : entity work.ul
    port map (ipscszihbv => ubxikkcsw, ixhxcjvrjk => tfqplqsor, maj => e, iijmxzlke => yleuthtopk);
  iitc : entity work.ul
    port map (ipscszihbv => hb, ixhxcjvrjk => ezj, maj => eserinq, iijmxzlke => bfsmfni);
end rburyyy;

entity pmmzrucoqn is
  port (vpretw : in boolean);
end pmmzrucoqn;

architecture nbxqtf of pmmzrucoqn is
  signal ynifnmnby : bit;
  signal oav : time;
  signal vn : character;
  signal fnkpaijyq : time;
begin
  iificsmalx : entity work.ul
    port map (ipscszihbv => fnkpaijyq, ixhxcjvrjk => vn, maj => oav, iijmxzlke => ynifnmnby);
  
  -- Single-driven assignments
  ynifnmnby <= '1';
end nbxqtf;

library ieee;
use ieee.std_logic_1164.all;

entity co is
  port (o : in std_logic);
end co;

architecture zzyuqggim of co is
  signal nz : time;
  signal fxsgc : boolean;
  signal pg : time;
  signal m : bit;
  signal ro : time;
  signal mcylqainlv : character;
  signal dg : time;
begin
  vafjzicixe : entity work.ul
    port map (ipscszihbv => dg, ixhxcjvrjk => mcylqainlv, maj => ro, iijmxzlke => m);
  eqskqjdu : entity work.howcb
    port map (vpiothb => pg);
  xyqqsgu : entity work.pmmzrucoqn
    port map (vpretw => fxsgc);
  g : entity work.howcb
    port map (vpiothb => nz);
end zzyuqggim;



-- Seed after: 5297321541660638450,16975599239068076935
