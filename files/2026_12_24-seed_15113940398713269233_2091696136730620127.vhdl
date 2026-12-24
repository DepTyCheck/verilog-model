-- Seed: 15113940398713269233,2091696136730620127

entity z is
  port (dtcvscnz : in real; kzzbpg : out boolean_vector(1 to 0));
end z;

architecture zdcqumgb of z is
  
begin
  
end zdcqumgb;

entity v is
  port (xrdwvsz : inout time; e : buffer time; qsfv : in time);
end v;

architecture mnibqvuil of v is
  signal l : boolean_vector(1 to 0);
  signal ovtvo : boolean_vector(1 to 0);
  signal zncw : boolean_vector(1 to 0);
  signal fsqr : real;
  signal djlckfke : boolean_vector(1 to 0);
  signal rl : real;
begin
  zj : entity work.z
    port map (dtcvscnz => rl, kzzbpg => djlckfke);
  txerpjp : entity work.z
    port map (dtcvscnz => fsqr, kzzbpg => zncw);
  xfviaseoyu : entity work.z
    port map (dtcvscnz => rl, kzzbpg => ovtvo);
  wvlzs : entity work.z
    port map (dtcvscnz => rl, kzzbpg => l);
  
  -- Single-driven assignments
  fsqr <= rl;
  xrdwvsz <= 3.1_0_4_1 ns;
  e <= 01.2_4_4_1_0 ps;
end mnibqvuil;

entity udiv is
  port (qrajvbmdb : out time_vector(2 to 0); ibnoha : inout real);
end udiv;

architecture yoqkvtiuzk of udiv is
  signal htdxut : boolean_vector(1 to 0);
  signal xwbzj : time;
  signal wr : time;
  signal agjdfwlmg : boolean_vector(1 to 0);
begin
  vo : entity work.z
    port map (dtcvscnz => ibnoha, kzzbpg => agjdfwlmg);
  txshypl : entity work.v
    port map (xrdwvsz => wr, e => xwbzj, qsfv => wr);
  cbapdfqpai : entity work.z
    port map (dtcvscnz => ibnoha, kzzbpg => htdxut);
  
  -- Single-driven assignments
  ibnoha <= 8#3.6#;
  qrajvbmdb <= (others => 0 ns);
end yoqkvtiuzk;

entity btzo is
  port (jdilndmk : linkage time; nxkyadhems : buffer bit);
end btzo;

architecture hshlzsv of btzo is
  signal gbvtppv : time;
  signal iwdoxz : time;
  signal dyvjdld : time;
  signal nbtxeacet : boolean_vector(1 to 0);
  signal i : real;
  signal ugmbr : real;
  signal yytevq : time_vector(2 to 0);
begin
  vnvexndgw : entity work.udiv
    port map (qrajvbmdb => yytevq, ibnoha => ugmbr);
  thcccwvx : entity work.z
    port map (dtcvscnz => i, kzzbpg => nbtxeacet);
  vtkymisfg : entity work.v
    port map (xrdwvsz => dyvjdld, e => iwdoxz, qsfv => gbvtppv);
  
  -- Single-driven assignments
  nxkyadhems <= '0';
  i <= ugmbr;
end hshlzsv;



-- Seed after: 15180703098147597289,2091696136730620127
