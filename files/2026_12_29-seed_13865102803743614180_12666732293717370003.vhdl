-- Seed: 13865102803743614180,12666732293717370003

entity pttlgsvt is
  port (ubvlovyf : out real; hpcjqygxia : in time; ijxswyot : in time);
end pttlgsvt;

architecture cpxsf of pttlgsvt is
  
begin
  -- Single-driven assignments
  ubvlovyf <= 16#1_6_0_0_1.8#;
end cpxsf;

entity mbz is
  port (ofqipgnw : buffer real; hbbstwyrl : in real; kxfhnlc : buffer time; mioandwq : in time);
end mbz;

architecture ezyyrhbqr of mbz is
  signal renmovi : time;
  signal c : real;
  signal oa : time;
  signal sjbxtesfc : real;
  signal jagu : time;
  signal hpdaa : time;
  signal sqkvux : real;
begin
  jthitwymqd : entity work.pttlgsvt
    port map (ubvlovyf => sqkvux, hpcjqygxia => hpdaa, ijxswyot => hpdaa);
  yeiucjnavo : entity work.pttlgsvt
    port map (ubvlovyf => ofqipgnw, hpcjqygxia => jagu, ijxswyot => mioandwq);
  yesg : entity work.pttlgsvt
    port map (ubvlovyf => sjbxtesfc, hpcjqygxia => oa, ijxswyot => mioandwq);
  tri : entity work.pttlgsvt
    port map (ubvlovyf => c, hpcjqygxia => renmovi, ijxswyot => renmovi);
  
  -- Single-driven assignments
  oa <= 1 hr;
  hpdaa <= 1 sec;
  jagu <= 02324 ns;
  kxfhnlc <= 8#541# ns;
end ezyyrhbqr;



-- Seed after: 6573661540906850128,12666732293717370003
