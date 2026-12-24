//! 種類2：必ず通るべき確認を、通らないと先へ進めない作りにする。
//!
//! 注文の状態は、このファイルの外からは書き換えられない。変えられるのは、
//! 権限の確認を通った `Permit` か、署名の確認を通った `Signed` を持つときだけ。

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Role { 購入者, 店員, 管理者 }

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum State { 受付, 支払済, 発送済, 取消, 返金済 }

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Op { 支払う, 発送する, 取り消す, 返金する }

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Act { 見る, 操作(Op) }

pub struct User { pub id: u64, pub role: Role }

pub struct Order { owner: u64, state: State }

/// 権限の確認を通った印。`authorize` でしか作れない。
pub struct Permit<'a> { order: &'a mut Order, act: Act }

/// 署名の確認を通った通知。`verify` でしか作れない。
pub struct Signed<'a> { bytes: &'a [u8] }

fn allowed(role: Role, own: bool, state: State, act: Act) -> bool {
    let staff = role != Role::購入者;
    match act {
        Act::見る => staff || own,
        Act::操作(Op::支払う) => role == Role::購入者 && own && state == State::受付,
        Act::操作(Op::取り消す) => (staff || own) && state == State::受付,
        Act::操作(Op::発送する) => staff && state == State::支払済,
        Act::操作(Op::返金する) => role == Role::管理者 && matches!(state, State::支払済 | State::発送済),
    }
}

fn next(state: State, op: Op) -> Option<State> {
    match (state, op) {
        (State::受付, Op::支払う) => Some(State::支払済),
        (State::受付, Op::取り消す) => Some(State::取消),
        (State::支払済, Op::発送する) => Some(State::発送済),
        (State::支払済 | State::発送済, Op::返金する) => Some(State::返金済),
        _ => None,
    }
}

pub fn authorize<'a>(user: &User, order: &'a mut Order, act: Act) -> Option<Permit<'a>> {
    allowed(user.role, user.id == order.owner, order.state, act).then_some(Permit { order, act })
}

impl Permit<'_> {
    /// 許された操作を行う。注文が受け付けなければ `false`。
    pub fn run(self) -> bool {
        match self.act {
            Act::見る => true,
            Act::操作(op) => self.order.apply(op),
        }
    }
}

pub fn verify(signature_ok: bool, bytes: &[u8]) -> Option<Signed<'_>> {
    signature_ok.then_some(Signed { bytes })
}

impl Signed<'_> {
    pub fn bytes(&self) -> &[u8] { self.bytes }
}

impl Order {
    /// 保存してある注文を読み込む。
    pub fn load(owner: u64, state: State) -> Self { Order { owner, state } }

    pub fn state(&self) -> State { self.state }

    /// 決済会社の通知で支払済にする。
    pub fn paid_by(&mut self, _notice: &Signed) { self.apply(Op::支払う); }

    fn apply(&mut self, op: Op) -> bool {
        match next(self.state, op) {
            Some(state) => { self.state = state; true }
            None => false,
        }
    }
}
